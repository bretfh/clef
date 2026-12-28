(in-package #:keyway.studio)

(defun tab (self name title)
  (ui:button title :id (string-downcase name) :value name :on-activate :page
             :class (if (eq (page self) name) "tab current" "tab") :width 96 :height 36))

(defun page-buttons (self)
  (list (tab self :keyboard "Keyboard") (tab self :bindings "Bindings")
        (tab self :commands "Commands") (tab self :gestures "Gestures")
        (tab self :activity "Activity")))


(defun map-chooser (self)
  (ui:choice (loop for (name) in (maps self) collect (list name (pretty-name name)))
             (current-map self) :id "map" :on-change :map :class "picker" :width 155))

(defun mode-control (self)
  (unless (equal "GLOBAL" (current-map self))
    (ui:button (if (zerop (third (layer self))) "Enable" "Disable") :id "mode"
               :on-activate :mode :class "switch" :width 84 :disabled (or (draft self) (stale self)))))

(defun mode-row (self map)
  (let* ((name (first map)) (selected (equal name (current-map self)))
         (active (member name (fourth (status self)) :test #'equal))
         (reason (cond ((equal name "GLOBAL") "Base map")
                       ((plusp (third map)) "Enabled")
                       ((plusp (fourth map)) "Application")
                       (active "Held") (t "Inactive"))))
    (ui:button
     (ui:row (list (ui:column (list (ui:label (pretty-name name) :class "mode-name" :height 24)
                                    (ui:label reason :class "mode-info" :height 20))
                              :width :grow :height 44)
                   (ui:label (if active "●" "○") :class (if selected "active-mode" "mode-mark") :width 24))
             :align :center :height :grow)
     :accessible-name (pretty-name name) :id (fmt "layer-~A" name) :value name :on-activate :map
     :class (if selected "map current" "map") :width :grow :height 58)))

(defun mode-rail (self)
  (when (rail-visible-p self)
    (let* ((height (- (nth-value 1 (ui:size self)) (if (show-console-p self) +console-height+ 0)))
           (limit (max 1 (floor (- height 390) 61)))
           (layers (stable-sort (copy-list (maps self)) #'>
                                :key (lambda (m) (cond ((equal (first m) "GLOBAL") 0)
                                                       ((member (first m) (fourth (status self)) :test #'equal) 2)
                                                       (t 1))))))
      (ui:column
       (append
        (list (ui:label "MODES" :class "section" :height 32))
        (loop for m in layers repeat limit collect (mode-row self m))
        (list (ui:gap)
              (when (> (length layers) limit) (map-chooser self))
              (ui:menu "pages" (fmt "~A   ▾" (pretty-name (symbol-name (page self))))
                       '(("Keyboard" :page :keyboard) ("Bindings" :page :bindings)
                         ("Commands" :page :commands) ("Gestures" :page :gestures)
                         ("Activity" :page :activity))
                       :width :grow :class "nav")))
       :width +rail-width+ :height :grow :padding 14 :gap 3 :class "rail"))))

(defun connection-label (self)
  (let ((s (status self)))
    (if s (fmt "~A~@[  /  ~A~]" (second s) (when (plusp (length (third s))) (third s)))
        "Disconnected")))

(defun live-context (self)
  (let ((app (third (status self))))
    (ui:row
     (list (ui:label (pretty-name (or (first (fourth (status self))) "Global"))
                     :class "active-mode" :width :grow)
           (ui:label (if (plusp (length app)) (fmt "←   ~A focused" (pretty-name app))
                         (fmt "~A   ·   ~A" (second (status self)) (first (status self))))
                     :class "body" :width 162))
     :width 333 :height 40 :class "context" :align :center :gap 8)))

(defun current-inputs (self)
  (case (page self)
    (:keyboard (keyboard self))
    (:bindings (binding-table self))
    (:commands (ui:finder :id "command-list" :items (commands self) :label-of #'first :hint-of #'second
                          :prompt "Choose a command for the selected input" :on-choose :command
                          :width :grow :height :grow))
    (:gestures (if (fourth (registry self)) (gesture-table self)
                   (ui:label "No chords or timed sequences in this configuration." :class "muted" :width :grow)))))

(defun session-footer (self)
  (let* ((s (status self)) (issue (eighth s)) (ports (fifth s))
         (pending (/= (sixth s) (seventh s))))
    (when (footer-visible-p self)
      (ui:row
       (list (ui:label (cond ((plusp (length issue)) issue)
                             ((plusp (length (notice self))) (notice self))
                             (ports (fmt "Sources   ~{~A~^   ·   ~}" ports))
                             (t "Session keyboard"))
                       :class "filename" :width :grow)
             (ui:label (if pending (fmt "r~D applied   /   r~D pending" (sixth s) (seventh s))
                           (fmt "r~D applied" (sixth s))) :class "status" :width (if pending 260 110)))
       :class "footer" :height +footer-height+ :padding 5 :gap 12 :align :center))))

(defun page-bar (self)
  (when (tabs-visible-p self)
    (ui:row
     (append (page-buttons self) (list (ui:gap))
             (if (eq (page self) :activity)
                 (list (ui:button (if (watching self) "Stop and clear" "Watch input") :id "watch"
                                  :on-activate :watch :class "switch" :width 154))
                 (list (map-chooser self) (mode-control self))))
     :class "tabs" :height +tabs-height+ :padding 6 :align :center :gap 4)))

(defun file-menu (self)
  (let ((file (file-namestring (first (registry self)))))
    (ui:menu "file" (fmt "~A  ▾" file)
             (remove nil (list (list "Fetch current bindings" :connect)
                   (unless (equal (current-map self) "GLOBAL")
                     (list (if (zerop (third (layer self))) "Enable map" "Disable map") :mode nil
                           :disabled (or (draft self) (stale self))))
                   (list "Reload file" :reload nil :disabled (or (draft self) (stale self)))
                   (list "Session details" :session-details)))
             :class "filemenu" :width (if (compact-p self) 130 168))))

(defmethod ui:handle-action ((self main) (action (eql :session-details)) event)
  (declare (ignore event))
  (ui:dialog self
    (lambda ()
      (ui:column
       (list (ui:label "Session" :class "title" :height 40)
             (ui:label (connection-label self) :class "status")
             (ui:label (first (registry self)) :class "filename")
             (ui:label (fmt "Sources    ~{~A~^   ·   ~}" (fifth (status self))) :class "filename")
             (ui:label (fmt "Applied r~D    Submitted r~D" (sixth (status self)) (seventh (status self)))
                       :class "status"))
       :width :grow :height :grow :padding 22 :gap 9 :class "paper"))
    :id "session-details" :width 620 :height 226))

(defmethod ui:view ((self main))
  (ui:column
   (list
    (ui:row
     (list (clef-mark 46)
           (when (device self)
             (ui:row (list (ui:label "●" :class "device-dot" :width 18) (device-picker self))
                     :width (if (compact-p self) 200 252) :height 39 :class "device-frame"
                     :align :center :padding 5))
           (when (wide-p self) (ui:gap))
           (if (and (registry self) (wide-p self))
               (live-context self)
               (ui:label (connection-label self) :class "status" :width :grow))
           (when (wide-p self) (ui:gap))
           (when (registry self) (file-menu self))
           (when (or (null (registry self)) (eq :keyboard (page self)))
             (ui:button (cond ((listener self) "● REPL") ((show-console-p self) "REPL ↓") (t "REPL ↑"))
                        :id "toggle-console" :on-activate :toggle-console :class "tool" :width 78
                        :disabled (watching self)))
           (ui:button (if (eq (palette self) :dark) "☀  Light" "◐  Dark")
                      :id "theme" :on-activate :theme :class "tool" :width 86)
           (if (registry self)
               (ui:label (if (connected self) "●  Live" "Offline") :class "live" :width 78)
               (ui:button "Connect" :id "connect" :on-activate :connect :class "primary" :width 96)))
     :height +mast-height+ :padding 14 :gap 12 :align :center :class "mast")
    (if (registry self)
        (ui:column
         (list
          (page-bar self)
          (if (eq (page self) :activity)
              (ui:column (list (ui:label "Watching shows keys from every captured device. Leaving this page clears the list."
                                         :class "muted")
                               (activity-table self))
                         :class "paper" :padding 14 :width :grow :height :grow)
              (ui:row
               (list (mode-rail self)
                     (if (console-under-board-p self)
                         (ui:column (list (current-inputs self) (console-pane self))
                                    :width :grow :height :grow)
                         (current-inputs self))
                     (when (editor-visible-p self) (editor self)))
               :height :grow :width :grow)))
         :width :grow :height :grow)
        (ui:column
         (list (clef-mark 106)
               (ui:label "Waiting for Clef" :class "title" :height 36)
               (ui:label "Start the remapper in a terminal. This window connects automatically." :class "muted")
               (ui:label #+linux "clef run CONFIG /dev/input/by-id/YOUR-event-kbd"
                         #-linux "clef run CONFIG" :class "filename")
               (ui:label (notice self) :class "muted"))
         :align :center :justify :center :width :grow :height :grow :gap 12))
    (when (and (show-console-p self) (not (console-under-board-p self))) (console-pane self))
    (when (registry self) (session-footer self)))
   :width :grow :height :grow :class (if (eq (palette self) :dark) "shell dark" "shell light")
   :stylesheet *clef-style*))

(defun start (&optional session)
  (app:run (lambda () (make-client session)) :backend :sdl :width 1440 :height 850 :title "Clef"))
