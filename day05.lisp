(uiop:define-package :aoc-26/day05
  (:use :cl :aoc-26/utils)
  (:import-from :alexandria #:hash-table-keys)
  (:import-from :cl-ppcre #:split)
  (:documentation "--- Day 5: Rhythmic Factory ---"))

(in-package :aoc-26/day05)

(defun num (display n)
  (if (equal display (list 0))
      (list n)
      (append display (list n))))

(defun mul (display n)
  (number-to-digits (* (digits-to-number display) n)))

(defun div (display n)
  (number-to-digits (floor (digits-to-number display) n)))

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

(defun parse-button (string)
  (let ((contents (subseq string 1 (1- (length string)))))
    (cond ((string= "oct" contents)
           #'oct)
          ((string= "bksp" contents)
           #'bksp)
          ((= 4 (length contents))
           (let ((from (digit-char-p (char contents 0)))
                 (to (digit-char-p (char contents 3))))
             (lambda (display) (substitute to from display))))
          ((= 2 (length contents))
           (let ((prefix (char contents 0))
                 (value (digit-char-p (char contents 1))))
             (if (char= #\/ prefix)
                 (lambda (display) (div display value))
                 (lambda (display) (mul display value)))))
          (t (let ((value (digit-char-p (char contents 0))))
               (lambda (display) (num display value)))))))

(defun parse-input (line)
  (mapcar #'parse-button (split " " line)))

  (defun sum-maximums (buttons)
    (let ((seen (make-hash-table :test #'equal)))
      (labels ((dfs (display)
               (unless (gethash display seen)
                 (setf (gethash display seen) t)
                 (loop for button in buttons
                       for d = (funcall button display)
                       unless (> (length d) 4)
                         do (dfs d)))))
        (dfs '(0))
        (reduce #'+ (mapcar (lambda (display) (digits-to-number display)) (hash-table-keys seen))))))

(defun sum-three-buttons (buttons)
  (let ((seen (make-hash-table :test #'equal)))
    (labels ((dfs (display depth)
               (setf (gethash (cons display depth) seen) t)
               (unless (> depth 2)
                 (loop for button in buttons
                       for d = (funcall button display)
                       do (dfs d (1+ depth))))))
      (dfs '(0) 0)
      (reduce #'+
              (remove-duplicates
               (mapcar #'digits-to-number
                       (mapcar #'car (hash-table-keys seen))))))))

;; => 18787
(defun part1 (&optional (buttons (parse-input (read-input))))
  (sum-three-buttons buttons))

;; => 41068008
(defun part2 (&optional (buttons (parse-input (read-input))))
  (sum-maximums buttons))

;; => part1 4268
;; => part2 35332647
(defparameter *ex1* "[9] [*9] [/2] [1->9] [oct] [bksp]")
