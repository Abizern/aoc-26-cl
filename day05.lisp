(uiop:define-package :aoc-26/day05
  (:use :cl :aoc-26/utils)
  (:import-from :alexandria #:hash-table-keys)
  (:import-from :cl-ppcre #:split)
  (:documentation "--- Day 5: Rhythmic Factory ---"))

(in-package :aoc-26/day05)

(defun middle (str)
  (subseq str 1 (1- (length str))))

(defun parse-button (string)
  (let ((contents (middle string)))
    (cond ((string= contents "oct") (list :oct))
          ((string= contents "bksp") (list :bksp))
          ((= (length contents) 4)
           (list :rep
                 (digit-char-p (char contents 0))
                 (digit-char-p (char contents 3))))
          ((= (length contents) 2)
           (let ((prefix (char contents 0))
                 (value (digit-char-p (char contents 1))))
             (if (char= prefix #\/)
                 (list :div value)
                 (list :mul value))))
          (t (list :num (digit-char-p (char contents 0)))))))

(defun parse-input (line)
  (mapcar #'parse-button (split " " line)))

(defun num (display n)
  (if (equal display (list 0))
      (list n)
      (append display (list n))))

(defun mul (display n)
  (number-to-digits (* (digits-to-number display) n)))

(defun div (display n)
  (number-to-digits (floor (digits-to-number display) n)))

(defun rep (digits a b)
  (substitute b a digits))

(defun bksp (display)
  (if (= (length display) 1)
      (list 0)
      (butlast display)))

(defun oct (display)
  (let ((n (digits-to-number display)))
    (if (zerop n)
        '(0)
        (loop while (plusp n)
              collect (multiple-value-bind (q r) (floor n 8)
                        (setf n q)
                        r) into oct
              finally (return (nreverse oct))))))

(defun press-button (display button)
  (ecase (first button)
    (:num  (num display (second button)))
    (:mul  (mul display (second button)))
    (:div  (div display (second button)))
    (:rep  (rep display (second button) (third button)))
    (:oct  (oct display))
    (:bksp (bksp display))))

(defun sum-maximums (buttons)
  (let ((seen (make-hash-table :test #'equal)))
    (labels ((dfs (display)
             (unless (gethash display seen)
               (setf (gethash display seen) t)
               (loop for button in buttons
                     for d = (press-button display button)
                     unless (> (length d) 4)
                       do (dfs d)))))
      (dfs '(0))
      (reduce #'+ (mapcar (lambda (display) (digits-to-number display)) (hash-table-keys seen))))))

;; => 18787
(defun part1 (&optional (buttons (parse-input (read-input))))
  (let ((seen (make-hash-table :test #'eql)))
    (loop for b1 in buttons
          for d1 = (press-button '(0) b1)
          do (loop for b2 in buttons
                   for d2 = (press-button d1 b2)
                   do (loop for b3 in buttons
                            for d3 = (press-button d2 b3)
                            do (setf (gethash (digits-to-number d3) seen) t))))
    (loop for val being the hash-keys of seen
          sum val)))

;; => 41068008
(defun part2 (&optional (buttons (parse-input (read-input))))
  (sum-maximums buttons))

;; => part1 4268
;; => part2 35332647
(defparameter *ex1* "[9] [*9] [/2] [1->9] [oct] [bksp]")
