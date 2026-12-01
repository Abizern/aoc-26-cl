(uiop:define-package :aoc-26/day01
  (:use :cl :aoc-26/utils)
  (:documentation "--- Day 1: Dusty Shed ---"))

(in-package :aoc-26/day01)

(defun parse-input (lines)
  (mapcar #'parse-integer lines))

(defun id-counts (numbers)
  (let ((counts (make-hash-table)))
    (loop for number in numbers
          do (incf (gethash number counts 0)))
    (sort (loop for k being the hash-keys of counts using (hash-value v)
                collect (cons k v))
          #'> :key #'cdr)))

;; => 558775350
(defun part1 (&optional (input (parse-input (read-input :format :lines))))
  (let ((sorted-ids (mapcar #'car (id-counts input))))
    (apply #'* (subseq sorted-ids 0 3))))

;; => 85599756
(defun part2 (&optional (input (parse-input (read-input :format :lines))))
  (let ((sorted-ids (mapcar #'car (id-counts input))))
    (apply #'* (subseq (nreverse sorted-ids) 0 3))))

(defparameter *example* '(57 57  55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76))
