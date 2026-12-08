(uiop:define-package :aoc-26/day07
  (:use :cl :aoc-26/utils)
  (:import-from :alexandria #:hash-table-keys)
  (:import-from :cl-ppcre #:register-groups-bind)
  (:documentation "--- Day 7: Lava Flows ---"))

(in-package :aoc-26/day07)

;; For optimised SBCL builds, declare inside the function that needs it:
;;   (declare (optimize (speed 3) (safety 0) (debug 0)))

(defun parse-pos (string)
  (register-groups-bind (pos (#'parse-integer a b))
      ("([A-Z]+) is at (\\d+),(\\d+)" string)
    (list pos :POS  a b)))

(defun parse-offset (string)
  (register-groups-bind (pos (#'parse-integer a b) from)
      ("([A-Z]+) is ([+-]\\d+),([+-]\\d+) from ([A-Z]+)" string)
    (list pos :OFF from a b)))

(defun parse-between (string)
  (register-groups-bind (pos a b)
      ("([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" string)
    (list pos :BET a b)))

(defun coord (position loc-instructions &optional (shovel-deps nil))
  (let ((instruction (car (gethash position loc-instructions))))
    (when instruction
      (ecase (car instruction)
        (:POS (destructuring-bind (a b) (cdr instruction)
                (cons a b)))
        (:OFF (destructuring-bind (from a b) (cdr instruction)
                (let ((pos (coord from loc-instructions shovel-deps)))
                  (when pos
                    (when shovel-deps (setf (gethash from shovel-deps) t))
                    (cons (+ (car pos) a) (+ (cdr pos) b))))))
        (:BET (destructuring-bind (a b) (cdr instruction)
                (let ((pos-a (coord a loc-instructions shovel-deps))
                      (pos-b (coord b loc-instructions shovel-deps)))
                  (when (and pos-a pos-b)
                    (when shovel-deps (setf (gethash a shovel-deps) t
                                            (gethash b shovel-deps) t))
                    (cons (/ (+ (car pos-a) (car pos-b)) 2)
                          (/ (+ (cdr pos-a) (cdr pos-b)) 2))))))))))

;;; Poking at things

(defparameter *input* (parse-input (read-input :format :lines)))

(defun shovel-dependencies (loc-instructions)
  (let ((shovel-deps (make-hash-table :test #'equal)))
    (coord "SHOVEL" loc-instructions shovel-deps)
    shovel-deps))

(defun loc-instructions-part-2 (loc-instructions)
  (let ((exclusions (push "SHOVEL" (hash-table-keys (shovel-dependencies loc-instructions)))))
    (loop for exclusion in exclusions
          do (remhash exclusion loc-instructions))
    loc-instructions))


;;; Solutions

(defun parse-line (table line)
  (let ((instruction (or (parse-pos line)
                         (parse-offset line)
                         (parse-between line))))
    (push (cdr instruction) (gethash (car instruction) table))))

(defun parse-input (lines)
  (let ((loc-instructions (make-hash-table :test #'equal)))
    (mapc (lambda (line) (parse-line loc-instructions line)) lines)
    loc-instructions))

(defun format-location (loc)
  (format nil "~a,~a" (car loc) (cdr loc)))

;; => 17123,16607
(defun part1 (&optional (loc-instructions (parse-input (read-input :format :lines))))
  (format-location (coord "SHOVEL" loc-instructions)))

;; =>
(defun part2 (&optional (loc-instructions (parse-input (read-input :format :lines))))
  loc-instructions)

;; Development

;; => 10185,13797 for part1
(defparameter *ex1* '("A is at 10606,13707"
                      "B is +17,-161 from A"
                      "C is -91,+60 from D"
                      "E is at 10379,13888"
                      "G is +0,-0 from H"
                      "SHOVEL is between F and C"
                      "F is at 9960,13817"
                      "D is between E and B"))
