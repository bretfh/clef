(in-package #:keyway.studio)

(defun activity-table (self)
  (ui:table :id "events" :items (activity self) :key-of #'identity :tall 29
            :columns (list (list :time "Time (ms)" :width 128 :value #'first)
                           (list :device "Device" :width 224 :value #'second)
                           (list :input "Input" :width 176 :value #'third)
                           (list :output "Output" :value #'fourth))
            :width :grow :height :grow))

(defun gesture-table (self)
  (ui:table :id "gesture-table" :items (fourth (registry self)) :tall 32
            :columns (list (list :layer "Map" :width 130 :value #'first)
                           (list :kind "Kind" :width 105 :value #'second)
                           (list :input "Input" :width 150 :value (lambda (g) (fmt "~{~A~^  ~}" (third g))))
                           (list :output "Action" :value (lambda (g) (describe-action (fourth g))))
                           (list :delay "ms" :width 60 :value #'fifth))
            :width :grow :height :grow))
