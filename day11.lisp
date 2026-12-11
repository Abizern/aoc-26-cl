(uiop:define-package :aoc-26/day11
  (:use :cl :aoc-26/utils)
  (:import-from :cl-ppcre #:split #:all-matches-as-strings)
  (:import-from :uiop #:string-prefix-p)
  (:documentation "--- Day 11: Sprawling Warehouse ---"))

(in-package :aoc-26/day11)

;; For optimised SBCL builds, declare inside the function that needs it:
;;   (declare (optimize (speed 3) (safety 0) (debug 0)))

(defun parse-action (str)
  (let ((val (parse-integer (last1 (all-matches-as-strings "-?\\d+" str)))))
    (if (string-prefix-p "acc" str)
        (list :add val)
        (list :ref val))))

(defun parse-condition (str)
  (when str
    (let ((val (parse-integer (last1 (all-matches-as-strings "-?\\d+" str)))))
      (if (find #\< str)
          (list '< val)
          (list '> val)))))

(defun parse-line (line)
  (let ((sections (split " if " (second (split " = " line)))))
    (nconc (parse-action (first sections))
           (parse-condition (second sections)))))

(defun parse-input (lines)
  (mapcar #'parse-line lines))

(defun operation (op acc val)
  (ecase op
    (:add (+ acc val))
    (:ref (- val acc))))

(defun execute (acc instruction)
  (destructuring-bind (op val &optional test limit) instruction
    (if (or (null test) (funcall test acc limit))
        (operation op acc val)
        acc)))

(defun location-from (input instructions)
  (loop for instruction in instructions
        for acc = (execute input instruction) then (execute acc instruction)
        finally (return acc)))

;; => 16035002
(defun part1 (&optional (instructions (parse-input (read-input :format :lines))))
  (location-from 2026 instructions))

;; =>
(defun part2 (&optional (instructions (parse-input (read-input :format :lines))))
  instructions)

;; Development

;; => 3545 for part1
(defparameter *ex1* '("acc = acc + 48 if acc < 460"
                      "acc = 1538 - acc"
                      "acc = 2109 - acc if acc > 1055"
                      "acc = acc + 513"
                      "acc = acc + -8 if acc > 1554"
                      "acc = 3937 - acc"
                      "acc = 4773 - acc if acc > 2385"
                      "acc = acc + 1 if acc > 2380"
                      "acc = 4765 - acc if acc < 2382"
                      "acc = acc + -1 if acc < 2384"
                      "acc = 4769 - acc if acc < 2385"
                      "acc = acc + -359"))
