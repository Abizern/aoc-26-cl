(uiop:define-package :aoc-26/day12
  (:use :cl :aoc-26/utils)
  ;; (:import-from :cl-ppcre #:split #:register-groups-bind)
  (:documentation "--- Day 12: Unfathomable Workshop ---"))

(in-package :aoc-26/day12)

;; For optimised SBCL builds, declare inside the function that needs it:
;;   (declare (optimize (speed 3) (safety 0) (debug 0)))

(defun parse-line (line)
  line)

(defun parse-input (lines)
  (mapcar #'parse-line lines))

;; =>
(defun part1 (&optional (input (parse-input (read-input :format :lines))))
  input)

;; =>
(defun part2 (&optional (input (parse-input (read-input :format :lines))))
  input)
