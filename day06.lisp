(uiop:define-package :aoc-26/day06
  (:use :cl :aoc-26/utils)
  (:import-from :alexandria #:hash-table-keys #:hash-table-values)
  (:import-from :cl-ppcre #:all-matches-as-strings)
  (:documentation "--- Day 6: Obscured Airfield ---"))

(in-package :aoc-26/day06)

;; For optimised SBCL builds, declare inside the function that needs it:
;;   (declare (optimize (speed 3) (safety 0) (debug 0)))


(defun parse-line (line)
  (mapcar #'parse-integer (all-matches-as-strings "\\d+" line)))

(defun parse-input (lines)
  (let ((numbers (mapcar #'parse-line lines))
        (nodes (make-hash-table :test 'eql)))
    (loop for (head . tails) in numbers
          do (loop for tail in tails
                   do (push tail (gethash head nodes '()))
                      (push head (gethash tail nodes '()))))
    nodes))

(defun multi-intersection (lists &key (test #'eql))
  (if (null lists)
      nil
      (reduce (lambda (l1 l2) (intersection l1 l2  :test test))
              lists)))

(defun get-corners (nodes)
  (loop for k being the hash-key of nodes using (hash-value v)
        when (= 2 (length v))
          collect k))

(defun walk-diagonal (nodes corner)
  (labels ((recur (diagonal prev node)
             (push node diagonal)
             (let* ((nbrs (gethash node nodes))
                    (forward-nbrs (if prev
                                      (let ((side-nodes (intersection (gethash prev nodes) nbrs)))
                                        (set-difference nbrs side-nodes))
                                      nbrs))
                    (common (multi-intersection
                             (loop for n in forward-nbrs
                                   collect (gethash n nodes))))
                    (next-node (first (set-difference common diagonal))))
               (if (or (null next-node)
                       (/= (length forward-nbrs) 2))
                   (nreverse diagonal)
                   (recur diagonal node next-node)))))
    (recur '() nil corner)))


;; => 1352
(defun part1 (&optional (nodes (parse-input (read-input :format :lines))))
  (let* ((corners (get-corners nodes))
         (any-diagonal (walk-diagonal nodes (first corners)))
         (other-diagonal (walk-diagonal nodes (first (set-difference corners any-diagonal)))))
    (first (intersection any-diagonal other-diagonal))))

;; =>
(defun part2 (&optional (input (parse-input (read-input :format :lines))))
  input)

;;; Development

;; => 6 for part1
(defparameter *ex1* '("7-8"
                      "6-9,8"
                      "1-4,6"
                      "5-7,6,2"
                      "9-2,4"
                      "3-1"
                      "8-3"))
