(in-package #:clef-user)

;; Shared definition, independent state and timer on each physical press.
(defclass delayed-shift (behavior) ())

(defmethod handle-event ((action delayed-shift) event)
  (case (event-type event)
    (:press (schedule-timeout event 150))
    (:timeout (setf (event-state event) :shifted)
              (perform event :left-shift))
    (:release (unless (event-state event) (perform event :escape)))))

(define-key global-map :f6 (make-instance 'delayed-shift))
(define-chord '(:j :k) :escape :timeout 45)
(define-sequence '(:g :g) :home :timeout 300)
(define-mode reading "Navigate a document."
  (:j :down) (:k :up) (:u :page-up) (:d :page-down))
(activate-when 'reading (lambda (event) (eq :reading (event-context event))))
#+linux
(define-mode pointer "Pointer and scrolling."
  (:h (move-pointer -12 0)) (:l (move-pointer 12 0))
  (:u (scroll 1)) (:d (scroll -1)) (:f :mouse-left))
#+linux
(define-key global-map :f7 (while-held 'pointer))
