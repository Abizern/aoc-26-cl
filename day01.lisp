(uiop:define-package :aoc-26/day01
  (:use :cl :aoc-26/utils)
  (:documentation "--- Day 1: Dusty Shed ---"))

(in-package :aoc-26/day01)

(defun parse-input (lines)
  (mapcar #'parse-integer lines))

(defun sorted-ids (numbers)
  (mapcar #'car (sort (frequency-alist numbers) #'> :key #'cdr)))

;; => 558775350
(defun part1 (&optional (input (parse-input (read-input :format :lines))))
  (apply #'* (subseq (sorted-ids input) 0 3)))

;; => 85599756
(defun part2 (&optional (input (parse-input (read-input :format :lines))))
  (apply #'* (subseq (nreverse (sorted-ids input)) 0 3)))

(defun solve ()
  (solve-day (let* ((input (parse-input (read-input :format :lines)))
                    (list (sorted-ids input))
                    (top-3 (subseq list 0 3))
                    (bottom-3 (subseq (nreverse list) 0 3)))
               (values (apply #'* top-3)
                       (apply #'* bottom-3)))))

(defparameter *example* '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76))
