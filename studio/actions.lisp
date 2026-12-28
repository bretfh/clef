(in-package #:keyway.studio)

(defmethod ui:handle-action ((self main) (action (eql :connect)) event)
  (declare (ignore event))
  (submit self "fetch"))

(defmethod ui:handle-action :around ((self main) action event)
  (handler-case (call-next-method)
    (error (e) (setf (notice self) (princ-to-string e)))))

(defun select-input (self map key)
  (when (draft self) (error "Apply or discard the current edit first."))
  (setf (current-map self) map (selected self) key (notice self) ""))

(defun stage (self value &optional part)
  (when (stale self) (error "Fetch the new bindings first."))
  (setf (draft self) (if part (let ((data (copy-list (action-of self))))
                                 (setf (nth part data) value) data)
                          value)
        (notice self) "Apply to change the running keymap."))

(defmethod ui:handle-action ((self main) (action (eql :page)) event)
  (setf (page self) (ui:event-value event))
  (when (watching self)
    (setf (watching self) nil (activity self) nil)
    (poll-session self))
  (ui:focus self nil))

(defmethod ui:handle-action ((self main) (action (eql :device)) event)
  (choose-device self (ui:event-value event)))

(defmethod ui:handle-action ((self main) (action (eql :layout)) event)
  (reset-board self)
  (let ((value (ui:event-value event))) (setf (layout-override self) (unless (eq value :auto) value))))

(defmethod ui:handle-action ((self main) (action (eql :key)) event)
  (unless (fifth (drag self))
    (select-input self (current-map self) (ui:event-value event))))

(defmethod ui:handle-action ((self main) (action (eql :input)) event)
  (let ((text (ui:event-value event)))
    (select-input self (current-map self)
                  (or (some (lambda (k) (when (string-equal text k) (symbol-name k))) (k:key-names))
                      (k:key-description (k:kbd text))))))

(defmethod ui:handle-action ((self main) (action (eql :binding)) event)
  (apply #'select-input self (ui:event-value event)))

(defmethod ui:handle-action ((self main) (action (eql :map)) event)
  (select-input self (ui:event-value event) (selected self)))

(defmethod ui:handle-action ((self main) (action (eql :mode)) event)
  (declare (ignore event))
  (submit self "mode" (current-map self) (- 1 (third (layer self)))))

(defmethod ui:handle-action ((self main) (action (eql :pick)) event)
  (pick-action self (ui:event-value event)))

(defmethod ui:handle-action ((self main) (action (eql :replace)) event)
  (ui:close-dialog self)
  (let ((choice (ui:event-value event))) (stage self (cdr choice) (car choice))))

(defmethod ui:handle-action ((self main) (action (eql :send)) event)
  (stage self (list "Send" (k:key-description (k:kbd (ui:event-value event))))))

(defmethod ui:handle-action ((self main) (action (eql :command)) event)
  (stage self (list "Command" (first (ui:event-value event)))))

(defmethod ui:handle-action ((self main) (action (eql :dual)) event)
  (declare (ignore event))
  (stage self (list "Tap / hold" (action-of self) '("Key" "LEFT-CONTROL") 180 "HOLD" 0)))

(defmethod ui:handle-action ((self main) (action (eql :timeout)) event)
  (stage self (parse-integer (ui:event-value event)) 3))

(defmethod ui:handle-action ((self main) (action (eql :policy)) event)
  (stage self (ui:event-value event) 4))

(defmethod ui:handle-action ((self main) (action (eql :idle)) event)
  (stage self (parse-integer (ui:event-value event)) 5))

(defmethod ui:handle-action ((self main) (action (eql :discard)) event)
  (declare (ignore event))
  (setf (draft self) nil (notice self) "")
  (submit self "fetch"))

(defmethod ui:handle-action ((self main) (action (eql :apply)) event)
  (declare (ignore event))
  (when (and (draft self) (not (submitted-edit self)))
    (let ((old (binding self (selected self))))
      (setf (submitted-edit self) (list (current-map self) (selected self) old (draft self)))
      (submit self "bind" (current-map self) (selected self) (draft self)))))

(defmethod ui:handle-action ((self main) (action (eql :reload)) event)
  (declare (ignore event))
  (submit self "reload"))

(defmethod ui:handle-action ((self main) (action (eql :watch)) event)
  (declare (ignore event))
  (setf (watching self) (not (watching self)) (activity self) nil)
  (poll-session self))

(defmethod ui:handle-action ((self main) (action (eql :theme)) event)
  (declare (ignore event))
  (setf (palette self) (if (eq (palette self) :dark) :light :dark))
  (handler-case (save-palette (palette self))
    (error (condition)
      (setf (notice self) (fmt "Theme changed for this window only. ~A" condition)))))


(defmethod ui:handle-action ((self main) (action (eql :details)) event)
  (declare (ignore event))
  (setf (details self) (not (details self))))

(defmethod ui:handle-action ((self main) (action (eql :undo-edit)) event)
  (destructuring-bind (map key old new) (ui:event-value event)
    (declare (ignore new))
    (unless (assoc map (maps self) :test #'equal) (error "That map is no longer available."))
    (when old (select-input self map key) (stage self old))))

;; Decode the editable subset of registry actions, never evaluate server text.
(defun source-symbol (form)
  (destructuring-bind (quote name) form
    (unless (and (eq quote 'quote) (symbolp name)) (error "Expected a quoted name."))
    (symbol-name name)))

(defun source-action (form &optional nested)
  (cond
    ((eq form :pass) '("Pass" ""))
    ((eq form :ignore) '("Ignore" ""))
    ((member form (k:key-names)) (list "Key" (symbol-name form)))
    ((stringp form) (list "Send" (k:key-description (k:kbd form))))
    ((consp form)
     (case (car form)
       (quote (list "Command" (source-symbol form)))
       ((k:while-held k:toggle-mode)
        (destructuring-bind (op name) form
          (list (if (eq op 'k:while-held) "Hold" "Toggle") (source-symbol name))))
       (k:tap-hold
        (when nested (error "A tap/hold cannot contain another tap/hold."))
        (destructuring-bind (&key tap hold (timeout 180) (interrupt :hold) (prior-idle 0)) (cdr form)
          (let ((a (k:tap-hold :tap (source-action tap t) :hold (source-action hold t)
                               :timeout timeout :interrupt interrupt :prior-idle prior-idle)))
            (list "Tap / hold" (second a) (third a) (fourth a) (symbol-name (fifth a)) (sixth a)))))
       (t (error "Use a key, sequence, quoted command, mode action or tap-hold."))))
    (t (error "Unknown key or binding."))))

(defun read-action (text)
  (let ((*read-eval* nil) (*package* (find-package :clef-user))
        (*readtable* (copy-readtable nil)))
    (set-dispatch-macro-character #\# #\= (lambda (&rest args) (declare (ignore args)) (error "No circular input.")))
    (with-input-from-string (in text)
      (let ((form (read in)) (end (gensym)))
        (unless (eq end (read in nil end)) (error "Enter one action."))
        (source-action form)))))

(defmethod ui:handle-action ((self main) (action (eql :source)) event)
  (declare (ignore event))
  (let* ((key (selected self))
         (a (or (binding self key) (base-binding self key) (action-of self)))
         (source (action-source a)))
    (ui:dialog self
      (lambda ()
        (ui:column
         (list (ui:label (fmt "~A   /   ~A" (pretty-name (current-map self)) key) :class "title" :height 36)
               (ui:label "Enter one binding action. Press Enter to stage it, then Apply to submit." :class "muted")
               (ui:text-field source :id "source-form" :on-commit :stage-source :class "field" :width :grow :height 42)
               (ui:label (notice self) :class "muted"))
         :class "paper" :padding 22 :gap 10 :width :grow :height :grow))
      :id "source-dialog" :width (min 940 (- (ui:size self) 60)) :height 212)))

(defmethod ui:handle-action ((self main) (action (eql :stage-source)) event)
  (stage self (read-action (ui:event-value event)))
  (ui:close-dialog self))
