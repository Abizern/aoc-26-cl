(uiop:define-package :aoc-26/day11
  (:use :cl :aoc-26/utils)
  (:import-from :alexandria #:hash-table-keys)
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

(defun transform (op val lo hi)
  (ecase op
    (:add (cons (+ lo val) (+ hi val)))
    (:ref (cons (- val hi) (- val lo)))))

(defun split-range (lo hi test limit)
  (flet ((range (a b)
           (when (<= a b) (cons a b))))
    (ecase test
      (< (values (range lo (min hi (1- limit)))
                 (range (max lo limit) hi)))
      (> (values (range (max lo (1+ limit)) hi)
                 (range lo (min hi limit)))))))

(defun combine (ranges)
  (let ((events (make-hash-table)))
    (loop for ((lo . hi) . count) in ranges
          do (incf (gethash lo events 0) count)
             (decf (gethash (1+ hi) events 0) count))
    (loop with total = 0
          for (start end) on (sort (hash-table-keys events) #'<)
          do (incf total (gethash start events))
          when (and end (plusp total))
            collect (cons (cons start (1- end)) total))))

(defun fold (ranges instruction)
  (destructuring-bind (op val &optional test limit) instruction
    (combine
     (loop for ((lo . hi) . count) in ranges
           if (null test)
             collect (cons (transform op val lo hi) count)
           else
             nconc (multiple-value-bind (pass fail) (split-range lo hi test limit)
                     (nconc (when pass
                              (list (cons (transform op val (car pass) (cdr pass)) count)))
                            (when fail
                              (list (cons fail count)))))))))

(defun count-ranges (ranges target)
  (loop for ((lo . hi) . cnt) in ranges
        when (<= lo target hi)
          sum cnt))

;; => 16035002
(defun part1 (&optional (instructions (parse-input (read-input :format :lines))))
  (location-from 2026 instructions))

;; => 126962932793178
(defun part2 (&optional (instructions (parse-input (read-input :format :lines))))
  (let* ((start-range (list (cons (cons most-negative-fixnum most-positive-fixnum) 1)))
         (ranges (loop for instruction in instructions
                       for ranges = (fold start-range instruction) then (fold ranges instruction)
                       finally (return ranges))))
    (count-ranges ranges 2026)))

;; Development

;; => 3545 for part1n
;; => 40 for part2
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
