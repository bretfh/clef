(in-package #:keyway.studio)

(defconstant +rail-width+ 200)
(defconstant +toolbar-height+ 46)
(defconstant +legend-height+ 38)
(defconstant +key-gap+ 6)
(defconstant +min-pitch+ 48)
(defconstant +max-pitch+ 88)

(defun rail-visible-p (self)
  (and (wide-p self) (not (and (eq :keyboard (page self)) (hide-modes self)))))

(defun editor-visible-p (self)
  (not (and (eq :keyboard (page self)) (hide-inspector self))))

(defun tabs-visible-p (self)
  (or (not (rail-visible-p self)) (eq (page self) :activity)))

(defun footer-visible-p (self)
  (let ((s (status self)))
    (or (not (show-console-p self)) (/= (sixth s) (seventh s))
        (plusp (length (eighth s))) (plusp (length (notice self))))))

(defmethod ui:handle-action ((self main) (action (eql :toggle-panel)) event)
  (ecase (ui:event-value event)
    (:modes (setf (hide-modes self) (not (hide-modes self))))
    (:inspector (setf (hide-inspector self) (not (hide-inspector self))))))

(defun board-size (rows pitch)
  (values (- (round (* pitch (or (loop for row in rows maximize (reduce #'+ row :key #'key-width)) 1))) +key-gap+)
          (- (* pitch (max 1 (length rows))) +key-gap+)))

(defun board-offset (offset viewport extent)
  ;; A small board starts centered, a large one at its first row and column.
  ;; Allow panning even when the entire board fits. Keep part of it in reach.
  (let ((room (- viewport extent)) (margin (floor (min viewport extent) 3)))
    (if offset
        (round (max (- (min room 0) margin) (min (+ (max room 0) margin) offset)))
        (max 0 (floor room 2)))))

(defun board-origin (self width height)
  (multiple-value-bind (w h) (board-size (layout-rows self) (pitch self))
    (values (board-offset (pan-x self) width w) (board-offset (pan-y self) height h))))

(defun zoom-board (self delta &optional x y)
  (destructuring-bind (left top width height) (ui:bounds self "grid")
    (multiple-value-bind (ox oy) (board-origin self width height)
      (let* ((old (pitch self)) (new (max +min-pitch+ (min +max-pitch+ (round (+ old delta)))))
             (cx (if x (- x left) (/ width 2))) (cy (if y (- y top) (/ height 2))))
        (setf (pitch self) new
              (pan-x self) (round (- cx (* (- cx ox) (/ new old))))
              (pan-y self) (round (- cy (* (- cy oy) (/ new old)))))))))

(defmethod ui:handle-action ((self main) (action (eql :zoom)) event)
  (let ((step (ui:event-value event)))
    (if (zerop step) (reset-board self) (zoom-board self step))))

(defun on-grid-p (self x y)
  (let ((rect (ui:bounds self "grid")))
    (when (and rect (not (ui:dialog-open-p self)))
      (destructuring-bind (left top w h) rect
        (and (<= left x) (< x (+ left w)) (<= top y) (< y (+ top h)))))))

;; Leave click, focus, and accessibility with Studio's buttons. Only suppress
;; key activation on release if the pointer actually dragged the board.
(defmethod core:handle-event :around ((self main) event)
  (case (and (consp event) (first event))
    (:wheel
     (if (on-grid-p self (second event) (third event))
         (progn (zoom-board self (* 4 (signum (fourth event))) (second event) (third event))
                (ui:invalidate self) t)
         (call-next-method)))
    (:down
     (setf (drag self) nil)
     (prog1 (call-next-method)
       (let ((id (ui:pressed self)))
         (when (and id (or (equal id "grid") (uiop:string-prefix-p "key-" id))
                    (on-grid-p self (second event) (third event)))
           (destructuring-bind (left top w h) (ui:bounds self "grid")
             (declare (ignore left top))
             (multiple-value-bind (ox oy) (board-origin self w h)
               (setf (drag self) (list (second event) (third event) ox oy nil))))))))
    (:move
     (when (drag self)
       (destructuring-bind (x y ox oy moved) (drag self)
         (let ((dx (- (second event) x)) (dy (- (third event) y)))
           (when (or moved (> (max (abs dx) (abs dy)) 4))
             (setf (fifth (drag self)) t (pan-x self) (+ ox dx) (pan-y self) (+ oy dy))
             (ui:invalidate self)))))
     (call-next-method))
    ((:up :blur) (unwind-protect (call-next-method) (setf (drag self) nil)))
    (otherwise (call-next-method))))

(defun dotted-grid (self x y)
  (let ((color (if (eq :dark (palette self)) #x444c60 #xcbd0d8))
        (step (round (pitch self) 2)))
    (multiple-value-bind (width height) (ui:drawing-size)
      (loop for i from (mod (- x 4) step) below width by step do
        (loop for j from (mod (- y 4) step) below height by step do
          (canvas:box i j 2 2 color 150))))))

(defun keyboard-grid (self)
  (let* ((rows (layout-rows self))
         (padding (* 2 (inset self)))
         (width (- (ui:size self) padding (if (rail-visible-p self) +rail-width+ 0)
                   (if (editor-visible-p self) (editor-width self) 0)))
         (height (- (nth-value 1 (ui:size self)) padding +mast-height+
                    +toolbar-height+ +legend-height+ (* 2 +key-gap+)
                    (if (tabs-visible-p self) +tabs-height+ 0) (if (show-console-p self) +console-height+ 0)
                    (if (footer-visible-p self) +footer-height+ 0))))
    (multiple-value-bind (w h) (board-size rows (pitch self))
      (let ((x (board-offset (pan-x self) width w)) (y (board-offset (pan-y self) height h)))
        (ui:box
         (list (ui:surface (lambda () (dotted-grid self x y)) :id "grid" :fit :fill
                           :accessible-name "Drag keyboard or scroll to zoom" :on-pointer :grid)
               (ui:column (render-rows self rows +key-gap+ (pitch self)) :gap +key-gap+ :width w :height h
                          :style (list :position "absolute" :left x :top y)))
         :width :grow :height :grow :class "board")))))

(defmethod ui:handle-action ((self main) (action (eql :grid)) event)
  ;; The same gesture starts on the grid or any key.
  (declare (ignore event)))

(defun zoom-button (self label id step)
  (ui:button label :id id :on-activate :zoom :value step :class "zoom" :height 30
             :accessible-name (case step (-4 "Zoom out") (4 "Zoom in") (0 "Reset view"))
             :width (if (zerop step) 60 32)
             :disabled (or (and (minusp step) (= (pitch self) +min-pitch+))
                           (and (plusp step) (= (pitch self) +max-pitch+)))))

(defun keyboard (self)
  (let ((mouse (eq (board-layout self) :mouse)))
    (ui:column
     (list
      (ui:row (list (when (wide-p self)
                      (ui:button (if (hide-modes self) "›  Modes" "‹  Modes")
                                 :id "modes" :on-activate :toggle-panel :value :modes :class "tool" :width 82))
                    (ui:label (pretty-name (current-map self)) :class "title" :width :grow :height 42)
                    (when (and (rail-visible-p self)
                               (not (member (current-map self) (fourth (status self)) :test #'equal)))
                      (mode-control self))
                    (layout-picker self)
                    (ui:button (if (hide-inspector self) "Inspector  ‹" "Inspector  ›")
                               :id "inspector" :on-activate :toggle-panel :value :inspector :class "tool" :width 108))
              :height +toolbar-height+ :gap 8 :align :center)
      (if mouse (pointer-view self) (keyboard-grid self))
      (ui:row (list (ui:label "━   Override" :class "eventtitle" :width 105)
                    (ui:label "◩   Tap / hold" :class "status" :width 136)
                    (ui:label (if mouse (second (layer self)) "Drag to pan   ·   Scroll to zoom")
                              :class "muted" :width :grow)
                    (unless mouse (zoom-button self "−" "zoom-out" -4))
                    (unless mouse (zoom-button self "Reset" "reset" 0))
                    (unless mouse (zoom-button self "+" "zoom-in" 4)))
              :height +legend-height+ :gap 6 :align :center))
     :padding (inset self) :gap +key-gap+ :height :grow :width :grow)))
