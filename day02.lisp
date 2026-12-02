(uiop:define-package :aoc-26/day02
  (:use :cl :aoc-26/utils)
  (:documentation "--- Day 2: Fulminating Farmland ---"))

(in-package :aoc-26/day02)

(defun parse-input (line)
  (let ((ordering "roygbv"))
    (loop for c across line
          collect (position c ordering))))

(defconstant +cycle-length+ 6)

(defun distance (start end)
  (if (= start end)
      +cycle-length+
      (mod (- end start) +cycle-length+)))

(defun sorted-waypoints (alist)
  (let* ((red (assoc 0 alist))
         (rest (remove 0 alist :key #'car))
         (sorted (sort rest #'> :key #'car)))
    (if red
        (cons red sorted)
        sorted)))

;; => 3268
(defun part1 (&optional (input (parse-input (read-input))))
  (loop for start = 0 then end
        for end in input
        sum (distance start end)))

;; => 5575
(defun part2 (&optional (input (parse-input (read-input))))
  (let ((waypoints (sorted-waypoints (frequency-alist input))))
    (loop for start = 0 then end
          for (end . cnt) in waypoints
          sum (+ (distance start end)
                 (* +cycle-length+ (1- cnt))))))

(defparameter *ex1* "obbvb")
(defparameter *ex2* "roygbv")
(defparameter *ex3* "vbgyor")
(defparameter *ex4* "vvvvvv")
