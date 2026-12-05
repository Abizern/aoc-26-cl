(uiop:define-package :aoc-26/day05
  (:use :cl :aoc-26/utils)
  (:import-from :alexandria #:hash-table-keys)
  (:import-from :cl-ppcre #:split)
  (:documentation "--- Day 5: Rhythmic Factory ---"))

(in-package :aoc-26/day05)

(defun num (display n)
  (if (zerop display)
      n
      (+ n (* 10 display))))

(defun bksp (display)
  (floor display 10))

(defun oct (display)
  (if (zerop display)
      0
      (loop while (plusp display)
            collect (multiple-value-bind (q r) (floor display 8)
                      (setf display q)
                      r) into oct
            finally (return (digits-to-number (nreverse oct))))))

(defun parse-button (string)
  (let ((contents (subseq string 1 (1- (length string)))))
    (cond ((string= "oct" contents)
           #'oct)
          ((string= "bksp" contents)
           #'bksp)
          ((= 4 (length contents))
           (let ((from (digit-char-p (char contents 0)))
                 (to (digit-char-p (char contents 3))))
             (lambda (display)
               (digits-to-number (substitute to from (number-to-digits display))))))
          ((= 2 (length contents))
           (let ((prefix (char contents 0))
                 (value (digit-char-p (char contents 1))))
             (if (char= #\/ prefix)
                 (lambda (display) (floor display value))
                 (lambda (display) (* display value)))))
          (t (let ((value (digit-char-p (char contents 0))))
               (lambda (display) (num display value)))))))

(defun parse-input (line)
  (mapcar #'parse-button (split " " line)))

(defun sum-three-buttons (buttons)
  (let ((seen (make-hash-table :test #'equal)))
    (labels ((dfs (display depth)
               (setf (gethash (cons display depth) seen) t)
               (unless (> depth 2)
                 (loop for button in buttons
                       for d = (funcall button display)
                       do (dfs d (1+ depth))))))
      (dfs 0 0)
      (reduce #'+ (remove-duplicates (mapcar #'car (hash-table-keys seen)))))))

(defun sum-maximums (buttons)
  (let ((seen (make-hash-table :test #'eql)))
    (labels ((dfs (display)
               (unless (gethash display seen)
                 (setf (gethash display seen) t)
                 (loop for button in buttons
                       for d = (funcall button display)
                       unless (> d 9999)
                         do (dfs d)))))
      (dfs 0)
      (reduce #'+ (hash-table-keys seen)))))

;; => 18787
(defun part1 (&optional (buttons (parse-input (read-input))))
  (sum-three-buttons buttons))

;; => 41068008
(defun part2 (&optional (buttons (parse-input (read-input))))
  (sum-maximums buttons))

;; => part1 4268
;; => part2 35332647
(defparameter *ex1* "[9] [*9] [/2] [1->9] [oct] [bksp]")
