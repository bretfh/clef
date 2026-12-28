(in-package #:keyway.studio)

;; Both the prompt and the optional editor REPL execute in this image.
;; The remapper still exchanges typed registry data and never accepts source.
(defun clef.repl:modes ()
  "Names of active modes, in dispatch order."
  (with-client (self) (copy-list (fourth (status self)))))

(defun clef.repl:current-binding ()
  "Return the selected map, physical input and binding (including a draft)."
  (with-client (self)
    (values (current-map self) (selected self) (copy-tree (action-of self)))))

(defun clef.repl:lookup (input &optional map)
  "Look up a physical key or a printed shortcut in a particular map."
  (with-client (self)
    (let ((layer (assoc (string (or map (current-map self))) (maps self) :test #'string-equal)))
      (copy-tree (second (assoc (string input) (fifth layer) :test #'equal))))))

(defun clef.repl:stage-key (output)
  "Stage a key or sequence on the selected input. Apply from the inspector."
  (with-client (self)
    (stage self
           (etypecase output
             (keyword (unless (member output (k:key-names)) (error "Unknown key ~S" output))
                      (list "Key" (symbol-name output)))
             (string (list "Send" (k:key-description (k:kbd output))))))
    (setf (hide-inspector self) nil)
    (clef.repl:current-binding)))

(defun console-eval (self text)
  (let* ((*console-client* self)
         (*package* (find-package :clef.repl))
         (*read-eval* nil) (*print-circle* t) (*print-length* 25) (*print-level* 6)
         (*print-pretty* nil) (*standard-input* (make-string-input-stream "")))
    ;; Evaluated code can keep a reference to a stream after this call.
    (let* ((*standard-output* (make-string-output-stream))
           (*error-output* *standard-output*) (*trace-output* *standard-output*))
      (handler-case
          (with-input-from-string (in text)
            (loop with end = (gensym)
                  for form = (read in nil end) until (eq form end) do
              (let ((results (multiple-value-list (eval form))))
                (when results (format t "~&~{~S~^  ~}" results)))))
        (error (e) (format t "~&~A" e)))
      (get-output-stream-string *standard-output*))))

(defmethod ui:handle-action ((self main) (action (eql :console)) event)
  (let ((text (ui:event-value event)))
    (setf (console-lines self)
          (cons (fmt "CLEF.REPL> ~A" text)
                (last (uiop:split-string (console-eval self text) :separator '(#\Newline)) 3)))
    ;; A server button submits its own form without discarding text being typed.
    (when (uiop:string-prefix-p "prompt-" (ui:event-id event))
      (incf (console-id self)))
    (ui:focus self (fmt "prompt-~D" (console-id self)))))

(defmethod ui:handle-action ((self main) (action (eql :toggle-console)) event)
  (declare (ignore event))
  (setf (console-open self) (not (show-console-p self))))

(defmethod ui:handle-action ((self main) (action (eql :clear-log)) event)
  (declare (ignore event))
  (setf (activity self) nil))

(defun event-clock (ms)
  ;; The event clock is monotonic, not a wall-clock timestamp.
  (let ((ticks (parse-integer ms)))
    (fmt "~2,'0D:~2,'0D.~3,'0D" (mod (floor ticks 60000) 60)
         (mod (floor ticks 1000) 60) (mod ticks 1000))))

(defun log-pane (self)
  (ui:column
   (cons
    (ui:row (list (ui:label (if (watching self) "●  EVENT LOG" "EVENT LOG") :class "eventtitle" :width :grow)
                  (when (watching self)
                    (ui:button "Clear" :class "tool" :id "clear" :on-activate :clear-log :width 64))
                  (ui:button (if (watching self) "Stop and clear" "Watch input")
                             :id "watch" :on-activate :watch :class "tool" :width 126))
            :height 32 :align :center)
    (if (activity self)
        (loop for (ms device input output) in (activity self) repeat 4
              collect (ui:row (list (ui:label (event-clock ms) :class "filename" :width 112)
                                     (ui:label input :class "source-line" :width 156)
                                     (ui:label "→" :class "muted" :width 26)
                                     (ui:label output :class "code-line" :width :grow))
                              :height 24 :align :center))
        (list (ui:label (if (watching self) "Listening for events…"
                            "Watching reveals input from every captured device and application.")
                        :class "muted"))))
   :class "logpane" :width (floor (ui:size self) 2) :height :grow :padding 15 :gap 3))

(defun console-tools (self)
  (let ((server (listener self)))
    (ui:row
     (list (ui:label "REPL" :class "section" :width :grow)
           (unless (compact-p self)
             (ui:label #+miser "Miser / client" #-miser "SBCL  /  client" :class "filename" :width 138))
           (if server
               (ui:button (fmt "●  ~A   ~D" (string-capitalize (editor-server-backend server))
                               (editor-server-port server))
                          :id "server-info" :on-activate :console :value "(server-info)"
                          :class "tool" :width 144 :height 30)
               (ui:button "Slynk" :id "start-slynk" :on-activate :console :value "(start-slynk)"
                          :class "zoom" :width 72 :height 28))
           (if server
               (ui:button "Stop" :id "stop-listener" :on-activate :console :value "(stop-server)"
                          :class "zoom" :width 66 :height 28)
               (ui:button "Swank" :id "start-swank" :on-activate :console :value "(start-swank)"
                          :class "zoom" :width 72 :height 28)))
     :height 30 :align :center :gap 6)))

(defun console-pane (self)
  (ui:row
   (list (when (and (registry self) (not (console-under-board-p self))
                    (or (wide-p self) (watching self))) (log-pane self))
         (ui:column
          (append
           (list (console-tools self))
           (loop for line in (or (console-lines self)
                                 '("(modes)    (current-binding)    (lookup :space)"
                                   "Slynk and Swank allow local programs to run Lisp in this client."))
                 collect (ui:label line :class "source-line" :height 21))
           (list (ui:row
                  (list (ui:label "CLEF.REPL>" :class "code-line" :width 97)
                        (ui:text-field "" :id (fmt "prompt-~D" (console-id self))
                                       :on-commit :console :class "prompt" :width :grow :height 30))
                  :height 30 :align :center)))
          :class "console" :width :grow :height :grow :padding 15 :gap 2))
   :class "consolebar" :height +console-height+))
