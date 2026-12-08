(uiop:define-package :aoc-26/day08
  (:use :cl :aoc-26/utils)
  (:import-from :cl-ppcre #:all-matches-as-strings #:split)
  (:documentation "--- Day 8: Word Pass ---"))

(in-package :aoc-26/day08)

;; For optimised SBCL builds, declare inside the function that needs it:
;;   (declare (optimize (speed 3) (safety 0) (debug 0)))

(defstruct input
  seed
  start
  length)

(defun parse-input (lines)
  (let ((parts (mapcar (lambda (line) (second (split ": " line))) lines)))
    (make-input :seed (first parts)
                :start (parse-integer (second parts))
                :length (parse-integer (third parts)))))

(defun extend (word n)
  (let* ((start (1- n))
         (end (+ start n)))
    (concatenate 'string word (reverse (subseq word start end)))))

(defun generate-password (input)
  (let* ((seed (input-seed input))
         (start (1- (input-start input)))
         (length (input-length input))
         (target-length (+ start length)))
    (loop for word = seed then (extend word n)
          for n from 1
          while (<= (length word) target-length)
          finally (return (subseq word start target-length)))))

;; => pwdqrbdgkpbqrgkp
(defun part1 (&optional (input (parse-input (read-input :format :lines))))
  (generate-password input))

;; =>
(defun part2 (&optional (input (parse-input (read-input :format :lines))))
  input)

;;; Development

;; => dceacbed for part1
(defparameter *ex1* '("Seed: abcde"
                      "Password start: 60"
                      "Password length: 8"))
