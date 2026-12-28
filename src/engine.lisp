(in-package #:keyway)

;; A binding can be shared by many presses. An activation cannot.
(defstruct press key device binding map outputs mode deadline handler state modifier deferred shortcut)
(defstruct (input-event (:conc-name event-))
  time type key device context owner engine)
(defun event-application (event)
  "Return the application ID or NIL when the context has no known app."
  (let* ((context (event-context event))
         (app (typecase context
                (cons (getf context :application))
                (string context)
                (keyword (symbol-name context)))))
    (when (and (stringp app) (plusp (length app))) app)))

(defvar *current-event* nil)
(defvar *events*)

(defstruct (engine (:constructor make-engine (&optional (config *config*) backend)))
  config backend (now 0) context context-reader last-down presses (owners (make-hash-table)) reload
  ;; Physical keys include undecided prefixes and consumed chord members.
  down prefixes consumed shortcuts observer)

(defun input-down-p (engine key &optional device)
  (member (cons device key) (engine-down engine) :test #'equal))

(defun idle-p (engine)
  (not (or (engine-down engine) (engine-prefixes engine) (engine-shortcuts engine) (engine-presses engine))))

(defun active-modes (engine &optional event)
  "Held modes precede contextual modes, explicitly enabled modes and Global."
  (let ((config (engine-config engine))
        (event (or event (make-input-event :time (engine-now engine) :type :inspect
                                           :context (engine-context engine)))))
    (remove-duplicates
     (append (loop for p in (engine-presses engine)
                   when (press-mode p) collect (press-mode p))
             (loop for (mode . predicate) in (config-predicates config)
                   when (funcall predicate event) collect mode)
             (config-enabled config) (list global-map))
     :from-end t)))

(defun binding (map key config)
  (gethash key (layer-bindings (layer-of map config))))

(defun inspection-event (engine key)
  (make-input-event :time (engine-now engine) :key key :type :inspect :context (engine-context engine)))

(defun gestures-for (engine &optional key event)
  "List active input gestures in precedence order, optionally restricted to KEY."
  (loop with gestures = (config-gestures (engine-config engine))
        for map in (active-modes engine (or event (inspection-event engine key)))
        append (loop for g in gestures
                     when (and (eq map (gesture-map g)) (or (not key) (member key (gesture-keys g))))
                       collect g)))

(defun lookup (engine key &optional event)
  (when (or (stringp key) (key-sequence-p key)) (setf key (binding-key key)))
  (loop for map in (active-modes engine (or event (inspection-event engine key)))
        for entry = (binding map key (engine-config engine))
        when entry return (values (car entry) map)
        finally (return (values :pass global-map))))

(defun where-is (action engine &optional event)
  "Return effective bindings for ACTION."
  (let ((result nil) (target (if (stringp action) (kbd action) action)))
    (flet ((matches (key)
             (let ((value (lookup engine key event)))
               (if (key-sequence-p target) (equalp target value) (equal target value)))))
      (dolist (key (key-names)) (when (matches key) (push key result)))
      (dolist (map (active-modes engine event))
        (loop for key being the hash-keys of (layer-bindings (layer-of map (engine-config engine)))
              when (and (consp key) (matches key)) do (pushnew (%sequence key) result :test #'equalp))))
    (nreverse result)))

(defun describe-key (key engine &optional (out *standard-output*) event)
  "Explain the winning binding and every shadowed declaration."
  (setf key (binding-key key))
  (unless event (setf event (inspection-event engine key)))
  (dolist (g (gestures-for engine key event))
    (format out "~S ~S in ~S -> ~S (~D ms)~%" (gesture-kind g) (gesture-keys g)
            (gesture-map g) (gesture-action g) (gesture-timeout g)))
  (let ((config (engine-config engine)) (won nil))
    (format out "~A -> ~S~%" (key-label key) (lookup engine key event))
    (dolist (map (active-modes engine event))
      (let* ((entry (binding map key config))
             (command (gethash (car entry) (config-commands config))))
        (when entry
          (format out "  ~A ~S ~S  ~A~@[  (~A)~]~%"
                  (if won "shadowed" "active") map (car entry)
                  (layer-doc (layer-of map config)) (cdr entry))
          (when command (format out "    ~A~%" (command-doc command)))
          (setf won t))))))

(defun describe-bindings (engine &optional (out *standard-output*))
  (loop for map being the hash-keys of (config-maps (engine-config engine))
        using (hash-value layer) do
    (format out "~S~:[~; **~]  ~A~%" map (member map (active-modes engine)) (layer-doc layer))
    (dolist (key (key-names))
      (let ((entry (gethash key (layer-bindings layer))))
        (when entry (format out "  ~S -> ~S~%" key (car entry)))))
    (loop for key being the hash-keys of (layer-bindings layer) using (hash-value entry)
          when (consp key) do (format out "  ~A -> ~S~%" (key-label key) (car entry)))
    (dolist (g (config-gestures (engine-config engine)))
      (when (eq map (gesture-map g))
        (format out "  ~S ~S -> ~S (~D ms)~%" (gesture-kind g) (gesture-keys g)
                (gesture-action g) (gesture-timeout g))))))

(defun emit (engine type key)
  (push (list (engine-now engine) type key) *events*))

(defun acquire (engine p key)
  (when (= 1 (incf (gethash key (engine-owners engine) 0)))
    (emit engine :press key))
  (push key (press-outputs p)))

(defun release-output (engine key)
  (when (zerop (decf (gethash key (engine-owners engine))))
    (remhash key (engine-owners engine))
    (emit engine :release key)))

(defun drop-outputs (engine p)
  (dolist (key (press-outputs p)) (release-output engine key))
  (setf (press-outputs p) nil))

(defun drop-press (engine p)
  (drop-outputs engine p)
  (setf (engine-presses engine) (delete p (engine-presses engine))))

;; Logical modifiers include remaps and tap-hold decisions. A synthetic
;; chord's modifiers belong only to that output, never to shortcut lookup.
(defun show-modifiers (engine)
  (dolist (p (reverse (engine-presses engine)))
    (when (and (press-modifier p) (not (member (press-modifier p) (press-outputs p))))
      (setf (press-deferred p) nil)
      (acquire engine p (press-modifier p)))))

(defun hide-modifiers (engine)
  (dolist (p (engine-presses engine))
    (when (press-modifier p)
      (setf (press-deferred p) nil)
      (let ((key (press-modifier p)))
        (when (member key (press-outputs p))
          (release-output engine key)
          (setf (press-outputs p) (remove key (press-outputs p) :count 1)))))))

(defun output-key (engine p key event)
  (let ((bit (modifier-bit key)))
    (cond ((and bit (not (press-shortcut p)) (null (press-outputs p))
                (null (press-modifier p)))
           (setf (press-modifier p) key)
           (if (and (config-shortcuts-p (engine-config engine))
                    (loop for map in (active-modes engine event)
                          thereis (logtest bit (layer-modifier-mask (layer-of map (engine-config engine))))))
               (setf (press-deferred p) t)
               (acquire engine p key)))
          (t (unless (press-shortcut p) (show-modifiers engine))
             (acquire engine p key)))))

(defun tap-strokes (engine strokes)
  (hide-modifiers engine)
  (dolist (stroke strokes)
    (let ((p (make-press)))
      (dolist (key (stroke-keys stroke)) (acquire engine p key))
      (drop-outputs engine p))))

(defun event-state (event) (press-state (event-owner event)))
(defun (setf event-state) (value event) (setf (press-state (event-owner event)) value))

(defun schedule-timeout (event delay)
  "Replace this activation's deadline. NIL disarms it."
  (check-type delay (or null (integer 1 *)))
  (setf (press-deadline (event-owner event)) (when delay (+ (event-time event) delay))))

(defun notify-press (engine p type &optional cause)
  (let* ((*config* (engine-config engine))
         (*current-event*
           (make-input-event :type type :time (engine-now engine) :engine engine :owner p
                             :context (engine-context engine)
                             :key (if cause (event-key cause) (press-key p))
                             :device (if cause (event-device cause) (press-device p)))))
    (handle-event (press-handler p) *current-event*)))

(defun perform (event action)
  "Acquire a concrete action for this activation. Outputs release automatically."
  (let ((engine (event-engine event)) (p (event-owner event)))
    (unless (and (eq event *current-event*) (member p (engine-presses engine))
                 (not (eq :cancel (event-type event))))
      (error "PERFORM requires an active event."))
    (validate-action action (engine-config engine) (engine-backend engine) t)
    (cond ((eq action :ignore))
          ((or (stringp action) (key-sequence-p action))
           (tap-strokes engine (sequence-strokes (kbd action))))
          ((eq action :pass) (output-key engine p (press-key p) event))
          ((keywordp action) (output-key engine p action event))
          ((atom action) (error "Expected a concrete action, got ~S." action))
          (t
           (ecase (first action)
             (:chord (unless (press-shortcut p) (show-modifiers engine))
                     (dolist (key (rest action)) (acquire engine p key)))
             ((:move :scroll) (emit engine (car action) (rest action)))
             (:while-held (setf (press-mode p) (second action)))
             (:toggle-mode
              (let ((name (second action)) (config (engine-config engine)))
                (if (member name (config-enabled config))
                    (disable-mode name config) (enable-mode name config))))
             (:reload (setf (engine-reload engine) t)))))))

(defmethod handle-event ((handler t) (event input-event))
  ;; Simple outputs and commands participate in the same dispatch as extensions.
  (case (event-type event)
    (:press
     (let ((command (gethash handler (config-commands *config*))))
       (if command
           (let ((action (funcall (command-fn command))))
             (if (typep action 'behavior)
                 (progn (validate-behavior action *config* (engine-backend (event-engine event)))
                        (setf (press-handler (event-owner event)) action)
                        (handle-event action event))
                 (progn
                   (when (or (key-sequence-p action) (stringp action))
                     (setf (press-handler (event-owner event)) action))
                   (perform event action))))
           (perform event handler))))
    (:repeat
     (let ((outputs (press-outputs (event-owner event))))
       (if (and (press-shortcut (event-owner event)) (not (eq handler :pass)))
           (hide-modifiers (event-engine event))
           (when (and outputs (not (press-modifier (event-owner event))))
             (show-modifiers (event-engine event))))
       (cond ((or (key-sequence-p handler) (stringp handler)) (perform event handler))
             (outputs (emit (event-engine event) :repeat (car outputs)))
             ((and (consp handler) (member (first handler) '(:move :scroll)))
              (perform event handler)))))))

(defmethod handle-event ((handler behavior) (event input-event))
  (when (eq (event-type event) :press)
    (error "No press handler for ~A." (behavior-label handler))))

(defun hand (key)
  (cond ((member key '(:q :w :e :r :t :a :s :d :f :g :z :x :c :v :b)) :left)
        ((member key '(:y :u :i :o :p :h :j :k :l :semicolon :n :m :comma :period :slash)) :right)))

(defclass dual-role (behavior) ())
(defparameter *dual-role* (make-instance 'dual-role))

(defmethod handle-event ((handler dual-role) (event input-event))
  (let* ((p (event-owner event)) (engine (event-engine event))
         (last (engine-last-down engine)))
    (destructuring-bind (op tap hold timeout interrupt idle) (press-binding p)
      (declare (ignore op))
      (flet ((choose (action)
               (schedule-timeout event nil)
               (setf (press-handler p) action)
               (notify-press engine p :press)))
        (case (event-type event)
          (:press (if (and last (< (- (event-time event) last) idle))
                      (choose tap) (schedule-timeout event timeout)))
          (:timeout (choose hold))
          (:release (choose tap) (notify-press engine p :release))
          (:interrupt
           (case interrupt
             (:defer nil)
             (:tap (choose tap))
             (:hold (choose hold))
             (:opposite-hand
              (let ((side (hand (press-key p))))
                (choose (if (and side (eq side (hand (event-key event)))) tap hold)))))))))))

(defun interrupt-held (engine event)
  (dolist (p (engine-presses engine))
    (when (typep (press-handler p) 'behavior)
      (notify-press engine p :interrupt event))))

(defun begin-press (engine event &optional gesture shortcut)
  (let* ((key (event-key event)) (p (make-press :key key :device (event-device event) :shortcut shortcut)))
    (multiple-value-bind (action map)
        (cond (shortcut (values (car shortcut) (cdr shortcut)))
              (gesture (values (gesture-action gesture) (gesture-map gesture)))
              (t (lookup engine key event)))
      (setf (press-binding p) action (press-map p) map
            (press-handler p) (if (and (consp action) (eq :tap-hold (first action)))
                                  *dual-role* action))
      (push p (engine-presses engine))
      (notify-press engine p :press)
      (setf (engine-last-down engine) (engine-now engine))
      p)))

(defun finish-press (engine p type)
  (when (and (eq type :release) (press-deferred p))
    (acquire engine p (press-modifier p)))
  (unwind-protect
       (if (eq :cancel type)
           ;; A failing extension must never strand another owner's keys.
           (ignore-errors (notify-press engine p type))
           (notify-press engine p type))
    (drop-press engine p)))

(defun application-p (&rest ids)
  "Build an activation predicate matching one of the application IDs."
  (unless (and ids (every (lambda (id) (and (stringp id) (plusp (length id)))) ids))
    (error "Expected nonempty application IDs."))
  (lambda (event) (let ((id (event-application event)))
                    (and id (member id ids :test #'string-equal)))))

(defun except-applications (&rest ids)
  "Match known applications other than IDS. Unknown focus never matches."
  (let ((excluded (apply #'application-p ids)))
    (lambda (event) (and (event-application event) (not (funcall excluded event))))))
