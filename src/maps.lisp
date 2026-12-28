(in-package #:keyway)

(defconstant global-map :global)
(defstruct layer doc source (bindings (make-hash-table :test 'equal))
  (prefixes (make-hash-table :test 'equal)) (modifier-mask 0))
(defstruct gesture kind keys action timeout map)
(defstruct command doc fn source)
(defstruct (config (:constructor %config))
  (maps (make-hash-table)) (commands (make-hash-table)) enabled file predicates gestures shortcuts-p)

(defun make-config ()
  (let ((c (%config)))
    (setf (gethash global-map (config-maps c)) (make-layer :doc "Global bindings"))
    c))

(defvar *config* (make-config))

(defun layer-of (name &optional (config *config*))
  (or (gethash name (config-maps config)) (error "Unknown mode ~S." name)))

(defun define-key (map key action)
  "Bind a physical key, KBD object or shortcut string."
  (let* ((layer (layer-of map)) (key (binding-key key))
         (action (if (stringp action) (kbd action) action)))
    (when (and (keywordp key) (gethash (list (cons 0 key)) (layer-prefixes layer)))
      (error "Key ~S already starts a shortcut in ~S." key map))
    (when (consp key)
      (when (or (and (zerop (caar key)) (gethash (cdar key) (layer-bindings layer)))
                (gethash key (layer-prefixes layer))
                (loop for n from 1 below (length key)
                      thereis (gethash (subseq key 0 n) (layer-bindings layer))))
        (error "Ambiguous shortcut prefix for ~A in ~S." (key-label key) map))
      (setf (config-shortcuts-p *config*) t)
      (loop for n from 1 below (length key)
            do (setf (gethash (subseq key 0 n) (layer-prefixes layer)) t))
      (dolist (stroke key)
        (setf (layer-modifier-mask layer) (logior (car stroke) (layer-modifier-mask layer)))))
    (setf (gethash key (layer-bindings layer)) (cons action *load-truename*))
    action))

(defmacro define-mode (name doc &body bindings)
  "Define a sparse, documented map. Each action is an ordinary Lisp expression."
  `(progn
     (when (eq ',name global-map) (error "Reserved global mode."))
     (setf (gethash ',name (config-maps *config*))
           (make-layer :doc ,doc :source *load-truename*))
     ,@(loop for (key expr . extra) in bindings
             when extra do (error "Extra arguments for ~A." key)
             collect `(define-key ',name ,key ,expr))
     ',name))

(defmacro define-command (name () doc &body body)
  "Register a function that returns an action at press time."
  `(setf (gethash ',name (config-commands *config*))
         (make-command :doc ,doc :source *load-truename*
                       :fn (lambda () ,@body))))

(defun enable-mode (name &optional (config *config*))
  (layer-of name config)
  (unless (eq name global-map)
    (pushnew name (config-enabled config))))

(defun disable-mode (name &optional (config *config*))
  (setf (config-enabled config) (remove name (config-enabled config))))

(defun while-held (mode) (list :while-held mode))
(defun toggle-mode (mode) (list :toggle-mode mode))
(defun reload-config () '(:reload))
(defun chord (&rest keys) (cons :chord keys))

(defclass behavior () ()
  (:documentation "A reusable action. Store mutable per-press data in EVENT-STATE."))
(defgeneric handle-event (behavior event)
  (:documentation "Called for :press, :interrupt, :timeout, :repeat, :release and :cancel."))
(defgeneric validate-behavior (behavior config backend)
  (:method ((behavior behavior) config backend) (declare (ignore config backend)) t))
(defgeneric behavior-label (behavior)
  (:method ((behavior behavior)) (string-capitalize (class-name (class-of behavior)))))

(defun activate-when (mode predicate &optional (config *config*))
  "Activate MODE for events matching PREDICATE. NIL removes the predicate."
  (layer-of mode config)
  (when (eq mode global-map) (error "Global is always active."))
  (check-type predicate (or function null))
  (setf (config-predicates config)
        (remove mode (config-predicates config) :key #'car))
  (when predicate (push (cons mode predicate) (config-predicates config)))
  mode)

(defun register-gesture (kind keys action timeout map)
  (check-type timeout (integer 1 *))
  (unless (and (listp keys) (cdr keys)) (error "Expected at least two keys."))
  (mapc #'check-key keys)
  (when (eq kind :chord)
    (unless (= (length keys) (length (remove-duplicates keys)))
      (error "A chord needs distinct keys."))
    (setf keys (sort (copy-list keys) #'string<)))
  (let ((g (make-gesture :kind kind :keys keys :action action :map map :timeout timeout)))
    (setf (config-gestures *config*)
          (cons g (remove-if (lambda (old)
                               (and (eq kind (gesture-kind old)) (eq map (gesture-map old))
                                    (equal keys (gesture-keys old))))
                             (config-gestures *config*))))
    g))

(defun define-chord (keys action &key (timeout 45) (map global-map))
  "Bind overlapping physical keys in either order."
  (register-gesture :chord keys action timeout map))

(defun define-sequence (keys action &key (timeout 400) (map global-map))
  "Bind ordered presses within a single time window."
  (register-gesture :sequence keys action timeout map))

(defun move-pointer (dx dy) (list :move dx dy))
(defun scroll (vertical &optional (horizontal 0)) (list :scroll horizontal vertical))

(defun tap-hold (&key tap hold (timeout 180) (interrupt :hold) (prior-idle 0))
  "Resolve on release, timeout, or the next press. Times are in milliseconds."
  (check-type timeout (integer 1 *))
  (check-type prior-idle (integer 0 *))
  (check-type interrupt (member :tap :hold :opposite-hand :defer))
  (list :tap-hold tap hold timeout interrupt prior-idle))

(defun validate-action (action config &optional backend nested)
  (labels ((key (k)
             (check-key k)
             (when backend (native-code k backend))))
    (cond ((typep action 'behavior) (validate-behavior action config backend))
          ((or (stringp action) (key-sequence-p action))
           (dolist (stroke (sequence-strokes (kbd action))) (mapc #'key (stroke-keys stroke))))
          ((member action '(:pass :ignore)))
          ((keywordp action) (key action))
          ((gethash action (config-commands config)))
          ((consp action)
           (case (first action)
             ((:move :scroll)
              (when (eq backend :macos) (error "Pointer output needs a pointer backend."))
              (destructuring-bind (type x y) action
                (declare (ignore type))
                (check-type x (signed-byte 16)) (check-type y (signed-byte 16))))
             (:chord
              (unless (cdr action) (error "Empty chord."))
              (mapc #'key (cdr action)))
             ((:while-held :toggle-mode)
              (unless (= (length action) 2) (error "Expected a mode name in ~S." action))
              (layer-of (second action) config))
             (:reload)
             (:tap-hold
              (when nested (error "Nested tap-hold."))
              (destructuring-bind (op tap hold timeout interrupt prior-idle) action
                (declare (ignore op tap hold))
                (check-type timeout (integer 1 *))
                (check-type prior-idle (integer 0 *))
                (check-type interrupt (member :tap :hold :opposite-hand :defer)))
              (validate-action (second action) config backend t)
              (validate-action (third action) config backend t))
             (t (error "Unknown action ~S." action))))
          (t (error "Unknown command ~S." action)))))

(defun validate-config (config &optional backend)
  (dolist (g (config-gestures config))
    (layer-of (gesture-map g) config)
    (when backend
      (dolist (key (gesture-keys g))
        (native-code key backend)))
    (validate-action (gesture-action g) config backend))
  (loop for layer being the hash-values of (config-maps config) do
    (loop for key being the hash-keys of (layer-bindings layer) using (hash-value binding)
          do (when backend
               (if (consp key)
                   (dolist (stroke key)
                     (dolist (k (stroke-keys stroke)) (native-code k backend)))
                   (native-code key backend)))
             (validate-action (car binding) config backend)))
  config)

(defun load-config (path &optional backend)
  "Load trusted Lisp into a fresh binding registry. Return it only after validation."
  (let ((*config* (make-config)) (*package* (find-package :keyway-user)))
    (setf (config-file *config*) (truename path))
    (load path :verbose nil :print nil)
    (validate-config *config* backend)))
