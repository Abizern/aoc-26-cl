(uiop:define-package :aoc-26/day03
  (:use :cl :aoc-26/utils)
  (:documentation "--- Day 3: Foggy Forest ---"))

(in-package :aoc-26/day03)

(defun tree-p (char)
  (char= #\# char))

(defun trees (grid)
  (cells-matching grid #'tree-p))

(defun valid-arrangement-p (grid tl tr)
  (let* ((dr (- (car tr) (car tl)))
         (dc (- (cdr tr) (cdr tl)))
         (bl (let ((new-r (+ (car tl) dc))
                   (new-c (- (cdr tl) dr)))
               (when (array-in-bounds-p grid new-r new-c)
                 (cons new-r new-c))))
         (br (when bl
               (let ((new-r (+ (car bl) dr))
                     (new-c (+ (cdr bl) dc)))
                 (when (array-in-bounds-p grid new-r new-c)
                   (cons new-r new-c))))))
    (and bl
         br
         (tree-p (cell-value grid bl))
         (tree-p (cell-value grid br)))))

(defun corner-candidates (grid row-test)
  (let ((trees (trees grid)))
    (loop for (cell . rest) on trees
          for r = (car cell)
          for c = (cdr cell)
          collect (cons cell
                        (loop for other in rest
                              when (and (funcall row-test (car other) r)
                                        (> (cdr other) c))
                                collect other)))))

(defun count-valid-arrangements-tree (grid corner-candidate)
  (let ((tl (car corner-candidate))
        (trs (cdr corner-candidate)))
    (loop for tr in trs
          count (valid-arrangement-p grid tl tr))))

(defun count-valid-arrangements (grid row-test)
  (loop for corner-candidate in (corner-candidates grid row-test)
        sum (count-valid-arrangements-tree grid corner-candidate)))

;; => 283
(defun part1 (&optional (grid (lines-to-grid (read-input :format :lines))))
  (count-valid-arrangements grid #'=))

;; => 947
(defun part2 (&optional (grid (lines-to-grid (read-input :format :lines))))
  (count-valid-arrangements grid #'>=))

;;; Development

;; 2 in part 1
(defparameter *ex1* '(".##.."
                      ".##.#"
                      "....."
                      "#.##."
                      "..##."))

;; 30 in part 1
(defparameter *ex2* '("#####"
                      "#####"
                      "#####"
                      "#####"
                      "#####"))

;; 196 in part 2
(defparameter *ex3* '("#######"
                      "#######"
                      "#######"
                      "#######"
                      "#######"
                      "#######"
                      "#######"))

(defun check (part input expectation)
  (= expectation (funcall part (lines-to-grid input))))

(defun check-1 ()
  (check #'part1 *ex1* 2))

(defun check-2 ()
  (check #'part1 *ex2* 30))

(defun check-3 ()
  (check #'part2 *ex3* 196))
