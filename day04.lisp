(uiop:define-package :aoc-26/day04
  (:use :cl :aoc-26/utils)
  (:documentation "--- Day 4: Perilous Pier ---"))

(in-package :aoc-26/day04)

(defun valid-length-p (barcode length)
  (let ((pattern (make-array length :initial-element nil)))
    (loop for ch across barcode
          for i from 0
          for j = (mod i length)
          unless (char= ch #\?)
            do (let ((existing (aref pattern j)))
                 (cond ((null existing)
                        (setf (aref pattern j) ch))
                       ((char/= existing ch)
                        (return-from valid-length-p nil)))))
    t))

(defun min-instructions (barcode)
  (loop for l from 1 to (length barcode)
        when (valid-period-p barcode l)
          return l))

;; => 8041
(defun part1 (&optional (lines (read-input :format :lines)))
  (loop for line in lines
        sum (min-instructions line)))

;; =>
(defun part2 (&optional (input (read-input :format :lines)))
  input)

(defparameter *ex1* '("rgbrgbrgbr"
                      "?rv"
                      "o??v???y"
                      "??bg?v??"
                      "??b?????"
                      "???"))
