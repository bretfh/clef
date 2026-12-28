(in-package #:keyway.studio)

;; A number leaves a gap in key units. (KEY WIDTH) is a wide cap.
;; Physical geometry and the list of key codes a controller can send
;; are different pieces of information.
(defparameter *typing-rows*
  '((:grave :1 :2 :3 :4 :5 :6 :7 :8 :9 :0 :minus :equal (:backspace 2))
    ((:tab 1.5) :q :w :e :r :t :y :u :i :o :p :left-bracket :right-bracket (:backslash 1.5))
    ((:caps-lock 1.75) :a :s :d :f :g :h :j :k :l :semicolon :quote (:enter 2.25))))

(defparameter *function-row*
  '(:escape .25 :f1 :f2 :f3 :f4 .25 :f5 :f6 :f7 :f8 .25 :f9 :f10 :f11 :f12))

(defparameter *shift-row*
  '((:left-shift 2.25) :z :x :c :v :b :n :m :comma :period :slash))

(defun bottom-row ()
  (if *mac-legends*
      '((:left-control 1.25) (:left-alt 1.25) (:left-super 1.25) (:space 6.25) :right-super)
      '((:left-control 1.25) (:left-super 1.25) (:left-alt 1.25) (:space 6.25) :right-alt)))

(defun q1-rows ()
  ;; Keychron Q1 v1 ANSI (3434:0100). Fn is local to the keyboard.
  (append (list (append *function-row* '(.25 :delete .25 :insert)))
          (mapcar (lambda (row nav) (append row (list .25 nav)))
                  *typing-rows* '(:page-up :page-down :home))
          (list (append *shift-row* '((:right-shift 1.75) .25 :up))
                (append (bottom-row) '(:fn :right-control .25 :left :down :right)))))

(defun compact-rows (arrows)
  (append (list (cons :escape (rest (first *typing-rows*)))) (rest *typing-rows*)
          (list (append *shift-row* (if arrows '((:right-shift 1.75) :up) '((:right-shift 2.75))))
                (if arrows (append (bottom-row) '(:right-control :left :down :right))
                    (append (subseq (bottom-row) 0 4)
                            (list (list (fifth (bottom-row)) 1.25) '(:fn 1.25)
                                  '(:menu 1.25) '(:right-control 1.25)))))))

(defun extended-rows (pad)
  (let ((rows (list '(:escape 1 :f1 :f2 :f3 :f4 .5 :f5 :f6 :f7 :f8 .5 :f9 :f10 :f11 :f12
                       .5 :print-screen :scroll-lock :pause)
                    (append (first *typing-rows*) '(.5 :insert :home :page-up))
                    (append (second *typing-rows*) '(.5 :delete :end :page-down))
                    (third *typing-rows*)
                    (append *shift-row* '((:right-shift 2.75) 1.5 :up))
                    (append (subseq (bottom-row) 0 4)
                            (list (list (fifth (bottom-row)) 1.25)
                                  (list (if *mac-legends* :right-alt :right-super) 1.25))
                            '((:menu 1.25) (:right-control 1.25) .5 :left :down :right)))))
    (if (not pad) rows
        (mapcar #'append rows
                '(nil (.5 :num-lock :kp-divide :kp-multiply :kp-minus)
                  (.5 :kp7 :kp8 :kp9 :kp-plus) (4 :kp4 :kp5 :kp6)
                  (1.5 :kp1 :kp2 :kp3 :kp-enter) (.5 (:kp0 2) :kp-dot))))))

(defun auto-layout (dev)
  (cond ((null dev) :full)
        ((eq :mouse (k:input-device-kind dev)) :mouse)
        ((and (eql #x3434 (k:input-device-vendor dev))
              (eql #x0100 (k:input-device-product dev))) :q1)
        ((k:input-device-keys dev) :reported)
        (t :full)))

(defun layout-name (key)
  (ecase key
    (:q1 "Q1 ANSI · 75%") (:mini "60%") (:compact "Compact + arrows") (:tkl "Tenkeyless")
    (:full "Full size") (:reported "Reported keys") (:mouse "Mouse buttons")
    (:all "All key codes")))

(defun board-layout (self)
  (or (layout-override self) (auto-layout (device self))))

(defun grid-rows (keys)
  (let ((columns (max 1 (ceiling (length keys) 6))))
    (loop for tail on keys by (lambda (rest) (nthcdr columns rest))
          collect (subseq tail 0 (min columns (length tail))))))

(defun layout-rows (self)
  (case (board-layout self)
    (:q1 (q1-rows))
    (:mini (compact-rows nil))
    (:compact (compact-rows t))
    (:tkl (extended-rows nil))
    (:full (extended-rows t))
    (:all (grid-rows (k:key-names)))
    (:reported
     (let ((keys (k:input-device-keys (device self))))
       (grid-rows (remove-if-not (lambda (key) (member key keys)) (k:key-names)))))))

(defun device-label (dev devices)
  (let ((name (k:input-device-name dev)))
    (if (> (count name devices :test #'equal :key #'k:input-device-name) 1)
        (fmt "~A · ~A" name (file-namestring (princ-to-string (first (k:input-device-ports dev)))))
        name)))

(defun device-picker (self)
  (when (devices self)
    (ui:choice (loop for dev in (devices self)
                     collect (list (k:input-device-id dev) (fmt "~A  ·  ~A" (device-label dev (devices self)) (k:input-device-transport dev))))
               (device-id self) :id "device" :on-change :device
               :width (if (compact-p self) 170 222) :height 36 :class "device")))

(defun layout-picker (self)
  (let ((auto (auto-layout (device self))))
    (ui:choice (cons (list :auto (fmt "Auto · ~A" (layout-name auto)))
                     (loop for key in (append (unless (eq auto :mouse) '(:mini :compact :q1 :tkl :full))
                                             (when (and (device self) (k:input-device-keys (device self))) '(:reported))
                                             '(:all))
                           collect (list key (layout-name key))))
               (or (layout-override self) :auto) :id "layout" :on-change :layout
               :width 190 :height 30 :class "switch")))

(defun key-width (spec)
  (typecase spec (number spec) (cons (second spec)) (t 1)))

(defun clef-mark (size)
  (ui:image :clef
            :width size :height size :accessible-name "Clef"))

(defun pointer-details (self dev keys)
  ;; The descriptor gives us usages, not positions on the mouse shell.
  ;; Keep their original numbers even when some usages are absent.
  (let* ((extra (loop for key in (k:mouse-buttons) when (and (extra-button-number key) (member key keys)) collect key))
         (w (if (compact-p self) 58 83))
         (h (if (short-p self) 36 48)))
    (ui:column
     (append
      (list (ui:label (k:input-device-name dev) :class "title" :height 28)
            (ui:label (fmt "~A   ·   ~D reported button code~:P"
                           (or (k:input-device-transport dev) "Pointer") (length keys))
                      :class "muted" :height 20)
            (ui:label (source-port self) :class "filename" :height 20))
      (when extra
        (cons (ui:box nil :height (if (short-p self) 1 10))
              (loop for tail on extra by #'cddddr
                    collect (ui:row (loop for key in tail repeat 4 collect (cap self key w))
                                    :gap 5 :height h)))))
     :width (+ (* 4 w) 15) :height :grow :gap (if (short-p self) 2 5) :justify :center)))

(defun pointer-view (self)
  (let* ((dev (device self)) (keys (k:input-device-keys dev))
         (thumb (remove-if-not (lambda (k) (member k keys)) '(:mouse-forward :mouse-back))))
    (ui:row
     (list
      (pointer-details self dev keys)
      (when thumb
        (ui:column (loop for key in thumb collect (cap self key 88))
                   :gap 6 :width 88 :height 100))
      (ui:column
       (list (ui:row (loop for key in '(:mouse-left :mouse-middle :mouse-right)
                           for w in '(85 76 85)
                           collect (if (member key keys) (cap self key w) (ui:box nil :width w)))
                     :gap 5 :height (if (short-p self) 72 100))
             (ui:gap)
             (clef-mark 46)
             (ui:gap))
       :padding 12 :class "pointer" :align :center :height (if (short-p self) 168 248) :width 282))
     :height :grow :gap (if (compact-p self) 8 28) :align :center :justify :center)))

(defun render-rows (self rows gap unit)
  (loop for row in rows collect
      (ui:row
       (loop with x = 0 for spec in row
             for start = (round (* x unit))
             do (incf x (key-width spec))
             collect (let ((width (- (round (* x unit)) start gap)))
                       (case spec
                         (:fn (ui:label "Fn" :class "local-key" :width width :height :grow))
                         (otherwise (if (numberp spec) (ui:box nil :width (max 0 width))
                                        (cap self spec width))))))
       :style '(:flex-basis 0) :height :grow :gap gap)))
