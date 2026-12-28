(in-package #:keyway)

(defstruct shortcut device strokes context deadline)
(defparameter *prefix-timeout* 1000)

(defun find-shortcut (engine event strokes)
  ;; A higher-priority plain binding shadows a lower map's plain prefix.
  (loop for map in (active-modes engine event)
        for layer = (layer-of map (engine-config engine))
        for entry = (gethash strokes (layer-bindings layer))
        when (and (null (cdr strokes)) (zerop (caar strokes))
                  (gethash (cdar strokes) (layer-bindings layer))) return nil
        when entry return (cons (car entry) map)
        when (gethash strokes (layer-prefixes layer)) return :prefix))

(defun forget-shortcut (engine pending &optional replay)
  (setf (engine-shortcuts engine) (delete pending (engine-shortcuts engine)))
  ;; Never type a buffered prefix into a newly focused application.
  (when (and replay (equal (shortcut-context pending) (engine-context engine)))
    (tap-strokes engine (shortcut-strokes pending))))

(defun route-shortcut (engine event)
  "Called after tap-hold interrupts, before timed physical gestures."
  (let* ((key (event-key event)) (device (event-device event))
         (pending (find device (engine-shortcuts engine) :key #'shortcut-device :test #'equal)))
    (when (or (modifier-bit key) (integerp key)) (return-from route-shortcut nil))
    (let* ((mask (loop with bits = 0 for p in (engine-presses engine)
                       when (press-modifier p)
                         do (setf bits (logior bits (modifier-bit (press-modifier p))))
                       finally (return bits)))
           (stroke (cons mask key))
           (strokes (append (when pending (shortcut-strokes pending)) (list stroke)))
           (match (find-shortcut engine event strokes)))
      (when pending
        (forget-shortcut engine pending (not match))
        (unless match
          (setf strokes (list stroke) match (find-shortcut engine event strokes))))
      (cond
        ((null match) nil)
        ((eq match :prefix)
         (hide-modifiers engine)
         (push (make-shortcut :device device :strokes strokes :context (engine-context engine)
                              :deadline (+ (engine-now engine) *prefix-timeout*))
               (engine-shortcuts engine))
         (push (cons (cons device key) nil) (engine-consumed engine))
         t)
        ((eq :pass (car match))
         (if (cdr strokes)
             (progn (tap-strokes engine strokes)
                    (push (cons (cons device key) nil) (engine-consumed engine)))
             (progn (show-modifiers engine) (begin-press engine event nil match)))
         t)
        (t
         (hide-modifiers engine)
         (begin-press engine event nil match)
         t)))))
