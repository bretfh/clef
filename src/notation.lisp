(in-package #:keyway)

;; Each stroke is (modifier-mask . physical-position). Both sides match
;; the same bit. Synthetic strokes use the left member of each pair.
(defparameter *modifier-names* '("C" "S" "M" "s"))

(defun modifier-bit (key)
  (let ((i (position key *modifiers*)))
    (when i (ash 1 (floor i 2)))))

(defun stroke-keys (stroke)
  (append (loop for (left right) on *modifiers* by #'cddr
                for i from 0 when (logbitp i (car stroke)) collect left)
          (list (cdr stroke))))

(defstruct (key-sequence (:constructor %sequence (strokes)) (:conc-name sequence-))
  (strokes nil :read-only t))

(defun parse-stroke (word)
  (let ((mask 0))
    (loop while (and (> (length word) 1) (char= #\- (char word 1)))
          for i = (position (subseq word 0 1) *modifier-names* :test #'equal)
          do (unless (and i (not (logbitp i mask)))
               (error "Unknown or duplicate modifier in ~S." word))
             (setf mask (logior mask (ash 1 i)) word (subseq word 2)))
    (when (and (> (length word) 2) (char= #\< (char word 0))
               (char= #\> (char word (1- (length word)))))
      (setf word (subseq word 1 (1- (length word)))))
    (let ((key (or (cdr (assoc word '(("return" . :enter) ("RET" . :enter)
                                       ("SPC" . :space) ("ESC" . :escape) ("-" . :minus)
                                       ("/" . :slash) ("." . :period) ("," . :comma))
                               :test #'string-equal))
                   (car (find word *codes* :key #'car :test #'string-equal)))))
      (unless (and key (not (modifier-bit key)))
        (error "Expected a non-modifier key in ~S." word))
      (cons mask key))))

(defun kbd (spec)
  "Parse C- (Control), M- (Alt), S- (Shift), s- (Super) and space-separated strokes."
  (etypecase spec
    (key-sequence spec)
    (keyword (kbd (symbol-name spec)))
    (string
     (let ((words (loop with spaces = '(#\Space #\Tab #\Newline)
                        with end = 0
                        for start = (position-if-not (lambda (c) (member c spaces)) spec :start end)
                        while start
                        do (setf end (position-if (lambda (c) (member c spaces)) spec :start start))
                        collect (subseq spec start end) while end)))
       (unless words (error "Empty key sequence."))
       (%sequence (mapcar #'parse-stroke words))))))

(defun key-description (spec)
  (with-output-to-string (out)
    (loop for (mask . key) in (sequence-strokes (kbd spec)) for first = t then nil
          do (unless first (write-char #\Space out))
             (loop for label in *modifier-names* for i from 0
                   when (logbitp i mask) do (format out "~A-" label))
             (format out (if (= 1 (length (symbol-name key))) "~(~A~)" "<~(~A~)>") key))))

(defmethod print-object ((seq key-sequence) stream)
  (print-unreadable-object (seq stream :type t)
    (write-string (key-description seq) stream)))

(defun send-keys (&rest specs)
  "Return an action that taps each stroke in order, bypassing input bindings."
  (unless specs (error "SEND-KEYS needs at least one stroke."))
  (%sequence (loop for spec in specs append (sequence-strokes (kbd spec)))))

(defun binding-key (spec)
  (if (keywordp spec) (check-key spec)
      (let ((strokes (sequence-strokes (kbd spec))))
        (if (and (null (rest strokes)) (zerop (caar strokes)))
            (cdar strokes) strokes))))

(defun key-label (key)
  (if (consp key) (key-description (%sequence key)) (format nil "~S" key)))
