(in-package #:clef-user)

(define-mode navigation
    "Hold Space for arrows, line ends and paging."
  (:h :left) (:j :down) (:k :up) (:l :right)
  (:a :home) (:e :end) (:u :page-up) (:d :page-down)
  (:r (reload-config)))

(define-key global-map :space
  (tap-hold :tap :space :hold (while-held 'navigation) :timeout 180))

(define-command select-all ()
  "Select everything using this platform's shortcut."
  (chord #+darwin :left-super #-darwin :left-control :a))

(define-key 'navigation :s 'select-all)
