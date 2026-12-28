(in-package #:keyway)

(defun run-report-test (function)
  (let ((path (asdf:system-relative-pathname "keyway" "build/driverkit/reports.log"))
        (sink (asdf:system-relative-pathname "keyway" "build/driverkit/test-sink")))
    (with-open-file (log path :direction :output :if-exists :supersede)
      (call-with-bridge function (namestring sink) nil log))
    (uiop:read-file-lines path)))

(let ((lines
        (run-report-test
         (lambda (sink)
           (bridge-frame sink 0 0 0)
           (bridge-output sink '((0 :press :left-control) (0 :press :a) (1 :repeat :a)
                                 (2 :release :a) (3 :release :left-control)
                                 (4 :press :mouse-left) (5 :move (-130 28))
                                 (6 :scroll (0 -1)) (7 :release :mouse-left)
                                 (8 :press #xc00e9) (9 :press #xff010005)
                                 (10 :press #xff0003) (11 :press :caps-lock)))))))
  (assert (equal lines '("key 1" "key 1 4" "key 1" "key 0"
                         "pointer 1 0 0 0 0" "pointer 1 -127 28 0 0" "pointer 1 -3 0 0 0"
                         "pointer 1 0 0 0 -1" "pointer 0 0 0 0 0"
                         "aux 233" "aux 5" "aux 3" "key 0 57"
                         "key 0" "aux 0" "aux 0" "aux 0" "pointer 0 0 0 0 0"))))
(assert (handler-case (progn (run-report-test (lambda (sink) (bridge-frame sink 1 7 1))) nil)
          (error () t)))
(let ((lines (run-report-test
              (lambda (sink)
                (bridge-output sink '((0 :press :mouse-16) (1 :press :mouse-6)
                                      (2 :release :mouse-16) (3 :release :mouse-6)))))))
  (assert (equal (subseq lines 0 4) '("pointer 32768 0 0 0 0" "pointer 32800 0 0 0 0"
                                     "pointer 32 0 0 0 0" "pointer 0 0 0 0 0"))))
(format t "~&PASS private pipes, HID reports, signed pointer deltas, invalid frame and EOF cleanup~%")

(let ((reports
        (run-report-test
         (lambda (child)
           (bridge-output child '((0 :press :left-shift)))
           (loop repeat 35 while (sb-ext:process-alive-p child) do (sleep .1))
           (assert (not (sb-ext:process-alive-p child)))
           (assert (= 1 (sb-ext:process-exit-code child)))))))
  (assert (equal (subseq reports 0 2) '("key 2" "key 0"))))
(format t "~&PASS stalled sender watchdog clears held modifiers~%")
