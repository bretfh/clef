(in-package #:keyway.studio)

;; The board refers to physical US positions, regardless of the host's text layout.
;; Use familiar keycap symbols here and names in prose, search and the trace.
(defun modifier-label (key mac)
  (case key
    ((:left-shift :right-shift) "Shift")
    ((:left-control :right-control) "Ctrl")
    ((:left-alt :right-alt) (if mac "Option" "Alt"))
    ((:left-super :right-super) (if mac "Command" "Super"))))

(defparameter *mac-legends* #+darwin t #-darwin nil)

(defun extra-button-number (key)
  (let ((i (position key (k:mouse-buttons))))
    (when (and i (>= i 5)) (1+ i))))

(defun legend (key &optional (mac *mac-legends*))
  (let ((modifier (modifier-label key mac)))
    (cond (modifier (fmt "~A ~A" (if (member key '(:left-shift :left-control :left-alt :left-super))
                                     "Left" "Right") modifier))
          ((extra-button-number key) (fmt "Button ~D" (extra-button-number key)))
          ((eq key :enter) (if mac "Return" "Enter"))
          ((eq key :backspace) (if mac "Delete" "Backspace"))
          ((eq key :delete) (if mac "Forward Delete" "Delete"))
          ((member key '(:left :right :up :down)) (fmt "~A arrow" (string-capitalize key)))
          ((uiop:string-prefix-p "KP" (symbol-name key))
           (fmt "Numpad ~A" (string-capitalize (string-left-trim "-" (subseq (symbol-name key) 2)))))
          ((= 1 (length (symbol-name key))) (symbol-name key))
          (t (string-capitalize (substitute #\Space #\- (symbol-name key)))))))

(defun key-face (key &optional (mac *mac-legends*))
  (case key
    (:mouse-left "Left") (:mouse-right "Right") (:mouse-middle "Middle")
    (:mouse-back "Back") (:mouse-forward "Forward")
    (:print-screen "Prt") (:pause "Pau")
    (:insert "Ins") (:delete (if mac "Fwd" "Del")) (:scroll-lock "Scr")
    (:num-lock "Num") (:kp-plus "+") (:kp-minus "−") (:kp-dot ".") (:kp-divide "/")
    (:kp-multiply "×") (:kp-enter "↵")
    ((:kp0 :kp1 :kp2 :kp3 :kp4 :kp5 :kp6 :kp7 :kp8 :kp9) (subseq (symbol-name key) 2))
    (:page-up "PgUp") (:page-down "PgDn") (:escape "Esc") (:left "←") (:right "→") (:up "↑") (:down "↓")
    (:left-bracket "[") (:right-bracket "]") (:grave "`")
    (:quote "'") (:backslash "\\") (:comma ",") (:period ".") (:slash "/")
    (:minus "-") (:equal "=") (:semicolon ";") (:caps-lock "Caps Lock")
    ((:left-super :right-super) (if mac "Cmd" "Super"))
    ((:left-alt :right-alt) (if mac "Opt" "Alt"))
    (otherwise (let ((n (extra-button-number key)))
                 (if n (fmt "B~D" n) (or (modifier-label key mac) (legend key mac)))))))

(defun compact-key-name (key &optional (mac *mac-legends*))
  ;; Position distinguishes the two physical Shift caps. It cannot tell
  ;; anyone which Shift a different key emits.
  (if (modifier-label key mac)
      (fmt "~A ~A" (char (symbol-name key) 0) (key-face key mac))
      (key-face key mac)))

(defun pretty-name (name)
  (if (= 1 (length name)) name (string-capitalize (substitute #\Space #\- name))))

(defun describe-action (data)
  (destructuring-bind (kind value &rest options) data
    (cond ((equal kind "Tap / hold")
           (fmt "~A  /  ~A" (describe-action value) (describe-action (first options))))
          ((equal kind "Pass") "Pass through")
          ((equal kind "Ignore") "Ignore")
          ((member kind '("Key" "Command") :test #'equal) (pretty-name value))
          ((member kind '("Hold" "Toggle") :test #'equal) (fmt "~A ~A" kind (pretty-name value)))
          (t value))))

(defun cap-text (action key width)
  (if (and (equal "Tap / hold" (first action))
           (member (second action) (list '("Pass" "") (list "Key" key)) :test #'equal))
      (let* ((hold (third action))
             (physical (and (equal "Key" (first hold))
                            (find (second hold) (k:key-names) :test #'string-equal))))
        (if (and physical (< width 88))
            (if (< width 42)
                (case physical ((:left-control :right-control) "Ctrl") ((:left-shift :right-shift) "Shift")
                      (otherwise (key-face physical)))
                (compact-key-name physical))
            (describe-action hold)))
      (let ((text (describe-action action)))
        (cond ((>= width 80) text)
              ((equal text "Page Down") "PgDn")
              ((equal text "Page Up") "PgUp")
              ((equal text "Select All") "All")
              ((equal action '("Action" "(RELOAD)")) "↻")
              ((and (equal (first action) "Key")
                    (find (second action) '(:left :right :up :down) :test #'string-equal))
               (key-face (find (second action) '(:left :right :up :down) :test #'string-equal)))
              (t text)))))

(defun split-key (action width)
  (let ((half (floor (- width 4) 2)))
    (ui:box
     (list (ui:image :tap-hold :fit :fill :width :grow :height :grow)
           (ui:row (list (ui:label (describe-action (second action)) :class "face" :width half)
                         (ui:label (if (equal "Hold" (first (third action)))
                                       (pretty-name (second (third action)))
                                       (describe-action (third action))) :class "face" :width half))
                   :align :center :height :grow :width :grow :class "faces"))
     :class "split" :width :grow :height :grow)))

(defun cap (self spec width)
  (let* ((key (if (atom spec) spec (first spec)))
         (name (symbol-name key))
         (own (binding self name))
         (action (or own (base-binding self name)))
         (title (key-face key))
         (legend (when action (cap-text action name width))))
    (if (eq key :fn) (ui:label "Fn" :class "local-key" :width width :height :grow)
        (ui:button
         (cond ((and (equal "Tap / hold" (first action)) (>= width 220))
                (split-key action width))
               (action
                (ui:column
                 (list (ui:label title :class "letter" :height 20)
                       (ui:label legend :class (if (member legend '("←" "↑" "→" "↓" "↻") :test #'equal)
                                                   "arrow" "mapping") :height 17))
                 :justify :center :height :grow))
               (t title))
         :id (fmt "key-~A" name) :accessible-name title :on-activate :key :value name
         :width width :height :grow
         :class (fmt "cap ~A~A~A" (cond (own "bound") (action "bound inherited")
                                         ((> (length title) 1) "special") (t "plain"))
                     (cond ((and (watching self) (equal name (flash self))) " signal")
                           ((equal name (selected self)) " picked") (t ""))
                     (if (or (< width 45) (and (< width 64) (> (length title) 4))) " tight" ""))))))

(defun binding-rows (self)
  (loop for map in (maps self) append
    (loop for (key action) in (fifth map)
          collect (list (list (first map) key) (pretty-name (first map)) key
                        (first action) (describe-action action)))))

(defun binding-table (self)
  (ui:table :id "binding-table" :items (binding-rows self) :key-of #'first
            :on-select :binding :selected (list (list (current-map self) (selected self)))
            :columns (list (list :layer "Map" :width 155 :value #'second)
                           (list :input "Input" :width 130 :value #'third)
                           (list :type "Kind" :width 114 :value #'fourth)
                           (list :output "Action" :value #'fifth))
            :tall 32 :width :grow :height :grow))

(defun choices (self)
  (append '(("Pass" "") ("Ignore" ""))
          (loop for (name) in (commands self) collect (list "Command" name))
          (loop for (name) in (maps self) unless (equal name "GLOBAL")
                append (list (list "Hold" name) (list "Toggle" name)))
          (loop for key in (k:key-names) collect (list "Key" (symbol-name key)))))

(defun pick-action (self part)
  (ui:dialog self
    (lambda ()
      (ui:column
       (list (ui:label (case part (1 "Tap action") (2 "Hold action") (t "Choose an action")) :class "title")
             (ui:finder :id "options" :items (mapcar (lambda (item) (cons part item)) (choices self))
                        :label-of (lambda (item) (describe-action (cdr item)))
                        :hint-of #'second :prompt "Find a key, command or mode" :on-choose :replace
                        :width :grow :height :grow))
       :width :grow :height :grow :padding 18 :gap 12 :class "paper"))
    :id "picker" :width 450 :height 430))

(defun property-row (name control)
  (ui:row (list (ui:label name :width 78 :class "muted") control) :height 34 :gap 8 :align :center))

(defun form-editor (self)
  (let* ((action (action-of self)) (dual (equal (first action) "Tap / hold")))
    (ui:column
     (append
      (list (if (and (wide-p self) (not (draft self)))
                (ui:button "‹  Inspector" :id "summary" :on-activate :details :class "hint" :height 24)
                (ui:label "INSPECTOR" :class "section"))
            (ui:row (list (ui:label "Key or sequence" :class "muted" :width 128)
                          (ui:text-field (selected self) :id "input" :on-commit :input
                                         :class "field" :width :grow))
                    :align :center :height 34 :gap 6)
            (ui:label (pretty-name (selected self)) :class "keytitle" :height 36)
            (ui:label (fmt "~A   /   ~A" (pretty-name (current-map self)) (first action)) :class "eyebrow")
            (property-row (if dual "Tap" "Action")
                          (ui:button (describe-action (if dual (second action) action))
                                     :id "bind" :value (when dual 1) :on-activate :pick :class "field" :width :grow)))
      (if dual
          (list (property-row "Hold" (ui:button (describe-action (third action)) :id "hold" :value 2
                                                 :on-activate :pick :class "field" :width :grow))
                (property-row "Timeout" (ui:number-field (fourth action) :id "delay" :unit "ms" :low 1 :on-change :timeout))
                (property-row "Interrupt" (ui:choice '(("HOLD" "Hold") ("TAP" "Tap") ("OPPOSITE-HAND" "Opposite hand") ("DEFER" "Wait"))
                                                     (fifth action) :id "policy" :on-change :policy :width :grow))
                (property-row "Prior idle" (ui:number-field (sixth action) :id "idle" :unit "ms" :low 0 :on-change :idle))
                (ui:button "Replace both actions" :id "replace" :on-activate :pick :class "switch"))
          (list (ui:button "Add hold action" :id "dual" :on-activate :dual :class "switch")
                (ui:label "Send keys   ·   Enter to stage" :class "muted")
                (ui:text-field (if (equal (first action) "Send") (second action) "")
                               :id "send" :on-commit :send :class "field" :width :grow)
                (ui:label "Example   C-x C-f" :class "filename")))
      (list (ui:gap)
            (ui:row (list (ui:button "Discard" :id "discard" :on-activate :discard :class "tool"
                                     :disabled (null (draft self)) :width 88)
                          (ui:button "Apply" :id "apply" :on-activate :apply :class "primary"
                                     :disabled (or (not (connected self)) (stale self) (null (draft self)))
                                     :width :grow :height 38))
                    :height 38 :align :center :gap 8)))
     :class "side" :padding (inset self) :gap (if (or (short-p self) (show-console-p self)) 5 10)
     :width (editor-width self) :height :grow)))

(defun action-source (a)
  ;; Format the protocol's data for inspection only. Never read it as code.
  (destructuring-bind (kind value &rest more) a
    (cond ((equal kind "Key") (fmt ":~(~A~)" value))
          ((equal kind "Send") (fmt "~S" value))
          ((equal kind "Command") (fmt "'~(~A~)" value))
          ((equal kind "Hold") (fmt "(while-held '~(~A~))" value))
          ((equal kind "Toggle") (fmt "(toggle-mode '~(~A~))" value))
          ((equal kind "Pass") ":pass")
          ((equal kind "Ignore") ":ignore")
          ((equal kind "Tap / hold")
           (fmt "(tap-hold :tap ~A :hold ~A :timeout ~D :interrupt :~(~A~) :prior-idle ~D)"
                (action-source value) (action-source (first more)) (second more) (third more) (fourth more)))
          ((equal a '("Action" "(RELOAD)")) "(reload-config)")
          (t value))))

(defun source-lines (a)
  (if (equal (first a) "Tap / hold")
      (list "(tap-hold"
            (fmt "  :tap ~A" (action-source (second a)))
            "  :hold"
            (fmt "    ~A" (action-source (third a)))
            (fmt "  :timeout ~D~A~A)" (fourth a)
                 (if (equal (fifth a) "HOLD") "" (fmt " :interrupt :~(~A~)" (fifth a)))
                 (if (zerop (sixth a)) "" (fmt " :prior-idle ~D" (sixth a)))))
      (list (action-source a))))

(defun past-edits (self)
  (loop for item in (history self) for i below 3
        collect (destructuring-bind (map key old new) item
                  (ui:button (fmt "~A  ~A  →  ~A" key (if old (describe-action old) "Unbound")
                                  (describe-action new))
                             :id (fmt "undo-~D" i) :on-activate :undo-edit :value item
                             :accessible-name (fmt "Restore ~A in ~A" key map)
                             :class "previous" :disabled (null old) :height 27))))

(defun inspector (self)
  (let* ((key (selected self)) (own (binding self key))
         (fallback (and (null own) (base-binding self key)))
         (a (or own fallback (action-of self))) (dual (equal (first a) "Tap / hold")))
    (ui:column
     (append
      (list
       (ui:row (list (ui:label "INSPECTOR" :class "section" :width :grow)
                     (ui:label (if fallback "Global · inherited" (pretty-name (current-map self)))
                               :class "status" :width 150)) :height 34 :align :center)
       (ui:row (list (ui:label (if (find key (k:key-names) :test #'string-equal) (pretty-name key) key)
                              :class "keytitle" :height 44 :width :grow)
                     (ui:label (first a) :class "muted" :width 92))
               :height 46 :align :center)
       (ui:label (if dual (fmt "Tap for ~A." (describe-action (second a)))
                     (fmt "~A  →  ~A" key (describe-action a))) :class "body")
       (when dual (ui:label (if (equal (first (third a)) "Hold")
                                     (fmt "Hold to activate ~A." (pretty-name (second (third a))))
                                     (fmt "Hold for ~A." (describe-action (third a)))) :class "body"))
       (if fallback
           (ui:button "Edit inherited binding in Global  ↗" :id "inherited" :on-activate :map
                      :value "GLOBAL" :class "hint")
           (ui:button "Choose a key or sequence  ↗" :id "detail" :on-activate :details :class "hint"))
       (ui:button
        (ui:column (loop for text in (source-lines a) for i from 0
                         collect (ui:label text :height 24
                                           :class (case i (0 "operator") (3 "code-line") (t "source-line"))))
                   :height :grow :width :grow :justify :center)
        :id "bind" :accessible-name "Choose a replacement binding" :on-activate :pick
        :class "definition" :height (if dual 146 70))
       (ui:row
        (list (ui:button "Edit Lisp" :id "edit" :class "primary" :on-activate :source :height 37 :width :grow)
              (if dual
                  (ui:button (if fallback "Override" "Controls") :id "controls" :on-activate :details
                             :class "tool" :width 125)
                  (ui:button "Add hold action" :id "dual" :on-activate :dual :class "tool" :width 136)))
        :height 48 :gap 8 :align :center)
       (ui:label "UNDO HISTORY" :class "section" :height 32))
      (or (past-edits self) (list (ui:label "No edits in this session." :class "muted"))))
     :class "side" :width (editor-width self) :height :grow :padding 19 :gap 5)))

(defun editor (self)
  (if (and (wide-p self) (not (short-p self)) (not (details self)) (not (draft self)))
      (inspector self)
      (form-editor self)))
