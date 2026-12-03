(uiop:define-package :aoc-26/day03
  (:use :cl :aoc-26/utils)
  (:documentation "--- Day 3: Foggy Forest ---"))

(in-package :aoc-26/day03)

(defun tree-p (char)
  (char= #\# char))

(defun trees (grid)
  (cells-matching grid #'tree-p))

(defun diagonals (grid point)
  (loop for r from (1+ (car point)) below (grid-rows grid)
        for c from (1+ (cdr point)) below (grid-cols grid)
        collect (cons r c)))

(defun diagonal-trees (grid tree)
  (loop for d in (diagonals grid tree)
        when (tree-p (cell-value grid d))
          collect d))

(defun tree-dimension (tl br)
  (- (car br) (car tl)))

(defun square-arrangement-p (grid tl br)
  (let* ((dimension (tree-dimension tl br)))
    (and (tree-p (cell-value grid (cons (+ (car tl) dimension) (cdr tl))))
         (tree-p (cell-value grid (cons (car tl) (+ (cdr tl) dimension)))))))

(defun count-arrangements-tree (grid tree)
  (loop for d in (diagonal-trees grid tree)
        count (square-arrangement-p grid tree d)))

(defun count-arrangements (grid)
  (loop for tree in (trees grid)
        sum (count-arrangements-tree grid tree)))

;; => 283
(defun part1 (&optional (grid (lines-to-grid (read-input :format :lines))))
  (count-arrangements grid))

;; =>
(defun part2 (&optional (input (parse-input (read-input :format :lines))))
  input)

(defparameter *ex1* '(".##.."
                      ".##.#"
                      "....."
                      "#.##."
                      "..##."))

(defparameter *ex2* '("#####"
                      "#####"
                      "#####"
                      "#####"
                      "#####"))
