(in-package #:clef-user)

;; Caps Lock is an ordinary physical key in the DriverKit backend.
(define-key global-map :caps-lock
  (tap-hold :tap :escape :hold :left-control :timeout 180))

(define-mode navigation "Hold Space for arrows."
  (:h :left) (:j :down) (:k :up) (:l :right))

(define-key global-map :space
  (tap-hold :tap :space :hold (while-held 'navigation) :timeout 180))
