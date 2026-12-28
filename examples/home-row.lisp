(in-package #:clef-user)

(defun home-key (key modifier)
  (tap-hold :tap key :hold modifier :interrupt :opposite-hand
            :prior-idle 100 :timeout 190))

(define-mode home-row "Shift and Control on the home row."
  (:d (home-key :d :left-control))
  (:f (home-key :f :left-shift))
  (:j (home-key :j :right-shift))
  (:k (home-key :k :right-control)))

(enable-mode 'home-row)
(define-key global-map :f12 (toggle-mode 'home-row))
(define-key global-map :f11 (reload-config))
