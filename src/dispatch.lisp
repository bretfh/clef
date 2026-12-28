(in-package #:keyway)

(defstruct prefix device start candidates events)
(defun token (event) (cons (event-device event) (event-key event)))

(defun simple-edge (engine event)
  (let ((p (find-if (lambda (p)
                      (and (equal (press-device p) (event-device event))
                           (eql (press-key p) (event-key event))))
                    (engine-presses engine))))
    (ecase (event-type event)
      (:press (unless p (begin-press engine event)))
      (:repeat (when p (notify-press engine p :repeat)))
      (:release (when p (finish-press engine p :release))))))

(defun forget-prefix (engine prefix)
  (setf (engine-prefixes engine) (delete prefix (engine-prefixes engine))))

(defun flush-prefix (engine prefix)
  ;; Reissue unmatched edges at decision time, never backdate emitted events.
  (forget-prefix engine prefix)
  ;; Existing activations already saw the real input. Only notify presses
  ;; introduced by replay of the earlier edges in this same prefix.
  (let ((existing (copy-list (engine-presses engine))))
    (dolist (event (prefix-events prefix))
      (when (eq :press (event-type event))
        (dolist (p (engine-presses engine))
          (when (and (not (member p existing)) (typep (press-handler p) 'behavior))
            (notify-press engine p :interrupt event))))
      (simple-edge engine event))))

(defun prefix-keys (prefix)
  (loop for e in (prefix-events prefix) when (eq (event-type e) :press) collect (event-key e)))

(defun matches-prefix (keys kind gesture)
  (let ((wanted (gesture-keys gesture)))
    (and (<= (length keys) (length wanted))
         (ecase (gesture-kind gesture)
           (:chord (and (not (eq kind :release)) (subsetp keys wanted)))
           (:sequence (every #'eq keys wanted))))))

(defun complete-prefix (engine prefix event g)
  (forget-prefix engine prefix)
  (let ((p (begin-press engine event g)))
    ;; Release a chord on its first up, a sequence on the last key's up.
    (dolist (key (remove-duplicates (prefix-keys prefix)))
      (let ((device (event-device event)))
        (when (input-down-p engine key device)
          (push (cons (cons device key)
                      (when (or (eq :chord (gesture-kind g)) (eq key (event-key event))) p))
                (engine-consumed engine)))))))

(defun route-edge (engine event)
  (let* ((type (event-type event)) (device (event-device event))
         (prefix (find device (engine-prefixes engine) :key #'prefix-device :test #'equal))
         (consumed (assoc (token event) (engine-consumed engine) :test #'equal))
         (gestures (config-gestures (engine-config engine))))
    (cond
      (consumed
       (let ((p (cdr consumed)))
         (when (eq type :release)
           (setf (engine-consumed engine) (delete consumed (engine-consumed engine))))
         (when (member p (engine-presses engine))
           (if (eq type :release) (finish-press engine p :release)
               (notify-press engine p type)))))
      ((and prefix (or (eq type :press) (member (event-key event) (prefix-keys prefix))))
       (let* ((keys (append (prefix-keys prefix) (when (eq type :press) (list (event-key event)))))
              (matching (remove-if-not (lambda (g) (matches-prefix keys type g))
                                       (prefix-candidates prefix)))
              (winner (find (length keys) matching :key (lambda (g) (length (gesture-keys g))))))
         (cond ((null matching) (flush-prefix engine prefix) (route-edge engine event))
               ((eq type :repeat) nil)
               (t (when (eq type :press) (interrupt-held engine event))
                  (setf (prefix-candidates prefix) matching
                        (prefix-events prefix) (nconc (prefix-events prefix) (list event)))
                  (when winner (complete-prefix engine prefix event winner))))))
      ((eq type :press)
       ;; The interrupt may enable a mode that owns the new key.
       (interrupt-held engine event)
       (when (and (config-shortcuts-p (engine-config engine)) (route-shortcut engine event))
         (return-from route-edge))
       (let ((matching
               (when gestures
                 (loop for g in (gestures-for engine (event-key event) event)
                       when (matches-prefix (list (event-key event)) type g) collect g))))
         (if matching
             (push (make-prefix :device device :start (event-time event)
                                :candidates matching :events (list event))
                   (engine-prefixes engine))
             (begin-press engine event))))
      (t (simple-edge engine event)))))

(defun next-deadline (engine)
  (let (earliest)
    (flet ((consider (due)
             (when (and due (or (not earliest) (< due earliest))) (setf earliest due))))
      (dolist (p (engine-presses engine)) (consider (press-deadline p)))
      (dolist (pending (engine-shortcuts engine)) (consider (shortcut-deadline pending)))
      (dolist (prefix (engine-prefixes engine))
        (dolist (g (prefix-candidates prefix))
          (consider (+ (prefix-start prefix) (gesture-timeout g))))))
    earliest))

(defun tick (engine time)
  (check-type time (integer 0 *))
  (when (engine-context-reader engine)
    (setf (engine-context engine) (funcall (engine-context-reader engine))))
  (when (< time (engine-now engine)) (error "Time went backwards."))
  (dolist (pending (engine-shortcuts engine))
    (unless (equal (shortcut-context pending) (engine-context engine))
      (forget-shortcut engine pending)))
  (loop for due = (next-deadline engine) while (and due (<= due time)) do
    (setf (engine-now engine) due)
    (dolist (p (reverse (engine-presses engine)))
      (when (eql due (press-deadline p))
        (setf (press-deadline p) nil)
        (notify-press engine p :timeout)))
    (dolist (pending (engine-shortcuts engine))
      (when (<= (shortcut-deadline pending) due) (forget-shortcut engine pending t)))
    (dolist (prefix (engine-prefixes engine))
      (setf (prefix-candidates prefix)
            (remove-if (lambda (g) (<= (+ (prefix-start prefix) (gesture-timeout g)) due))
                       (prefix-candidates prefix)))
      (unless (prefix-candidates prefix) (flush-prefix engine prefix))))
  (setf (engine-now engine) time))

(defun report-events (engine input)
  (let ((output (nreverse *events*)))
    (let ((observer (engine-observer engine)))
      (when (and observer (or input output)) (funcall observer input output)))
    output))

(defun advance (engine time)
  "Run all deadlines through TIME in chronological order."
  (let ((*events* nil)) (tick engine time) (report-events engine nil)))

(defun dispatch-event (engine input)
  "Dispatch one physical edge. DEVICE identifies the physical source."
  (let* ((event (copy-input-event input)) (key (event-key event))
         (id (token event)) (*events* nil))
    (unless (integerp key) (check-key key))
    (tick engine (event-time event))
    (setf (event-context event) (engine-context engine))
    (let ((down (member id (engine-down engine) :test #'equal)))
      (ecase (event-type event)
        (:press (unless down (push id (engine-down engine)) (route-edge engine event)))
        (:repeat (when down (route-edge engine event)))
        (:release (when down
                    (setf (engine-down engine) (delete id (engine-down engine) :test #'equal))
                    (route-edge engine event)))))
    (report-events engine event)))

(defun feed (engine time type key &optional device)
  (dispatch-event engine (make-input-event :time time :type type :key key :device device)))

(defun release-device (engine device)
  "Cancel one source without releasing outputs owned by other sources."
  (let ((*events* nil))
    (setf (engine-down engine) (remove device (engine-down engine) :key #'car :test #'equal)
          (engine-shortcuts engine) (remove device (engine-shortcuts engine) :key #'shortcut-device :test #'equal)
          (engine-prefixes engine) (remove device (engine-prefixes engine) :key #'prefix-device :test #'equal)
          (engine-consumed engine) (remove device (engine-consumed engine) :key #'caar :test #'equal))
    (dolist (p (engine-presses engine))
      (when (equal device (press-device p)) (finish-press engine p :cancel)))
    (nreverse *events*)))

(defun release-all (engine)
  (let ((*events* nil))
    (dolist (p (engine-presses engine)) (finish-press engine p :cancel))
    (setf (engine-down engine) nil (engine-prefixes engine) nil (engine-shortcuts engine) nil
          (engine-consumed engine) nil (engine-last-down engine) nil)
    (nreverse *events*)))

(defun simulate (events &optional (config *config*))
  "Play (ms type key [device]) or (ms :wait) against a fresh engine."
  (let ((engine (make-engine (copy-config config))))
    (loop for (time type key device) in events
          append (case type
                   (:wait (advance engine time))
                   (:context (prog1 (advance engine time)
                               (setf (engine-context engine) key)
                               (advance engine time)))
                   (t (feed engine time type (check-key key) device))))))
