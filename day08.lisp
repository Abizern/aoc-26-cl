(uiop:define-package :aoc-26/day08
  (:use :cl :aoc-26/utils)
  (:import-from :cl-ppcre #:split)
  (:documentation "--- Day 8: Word Pass ---"))

(in-package :aoc-26/day08)

(defun tri (n)
  (/ (* (1+ n) n) 2))

(defstruct input
  seed
  start
  length)

(defun parse-input (lines)
  (let ((parts (mapcar (lambda (line) (second (split ": " line))) lines)))
    (make-input :seed (first parts)
                :start (parse-integer (second parts))
                :length (parse-integer (third parts)))))

(defun step-from-offset (offset)
  (let ((candidate (isqrt (* 2 offset))))
    (if (<= (tri candidate) offset)
        (1+ candidate)
        candidate)))

(defun source-index-from-offset (offset)
  (let* ((n (step-from-offset offset))
         (j (- offset (tri (1- n)))))
    (- (* 2 n) 2 j)))

(defun source-index-for-p-index (seed-length p-index)
  (loop for index = (1- p-index) then (source-index-from-offset offset)
        for offset = (- index seed-length)
        while (>= offset 0)
        finally (return index)))

(defun generate-password (input)
  (let* ((seed (input-seed input))
         (start (input-start input))
         (length (input-length input))
         (seed-length (length seed)))
    (coerce (loop for p-index from start below (+ start length)
                  collect (char seed (source-index-for-p-index seed-length p-index)))
            'string)))

;; => pwdqrbdgkpbqrgkp
(defun part1 (&optional (input (parse-input (read-input :format :lines))))
  (generate-password input))

;; => pwrgkbpwdqrggdbp
(defun part2 (&optional (input (parse-input (read-input :format :lines))))
  (incf (input-start input) 100000000000000)
  (generate-password input))

;;; Development

;; => dceacbed for part1
;; => edebcaac for part2
(defparameter *ex1* '("Seed: abcde"
                      "Password start: 60"
                      "Password length: 8"))
