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

(defun valid-arrangment-p (grid tl tr)
  (let ((dr (- (car tr) (car tl)))
        (dc (- (cdr tr) (cdr tl))))
    (labels ((bl ()
               (let ((new-r (+ (car tl) dc))
                     (new-c (- (cdr tl) dr)))
                 (if (array-in-bounds-p grid new-r new-c)
                     (cons new-r new-c)
                     nil)))
             (br (bl)
               (unless (null bl)
                 (let* ((new-r (+ (car bl) dr))
                        (new-c (+ (cdr bl) dc)))
                   (if (array-in-bounds-p grid new-r new-c)
                       (cons new-r new-c))))))
      (let* ((bl (bl))
             (br (br bl)))
        (and bl
             br
             (tree-p (cell-value grid bl))
             (tree-p (cell-value grid br)))))))

(defun corner-candidates (grid)
  (let ((trees (trees grid)))
    (loop for (cell . rest) on trees
          for r = (car cell)
          for c = (cdr cell)
          collect (cons cell
                        (loop for other in rest
                              when (and (> (car other) r)
                                        (> (cdr other) c))
                                collect other)))))

(defun count-arrangements-tree (grid tree)
  (loop for d in (diagonal-trees grid tree)
        count (square-arrangement-p grid tree d)))

(defun count-valid-arrangements-tree (grid corner-candidate)
  (let ((tl (car corner-candidate))
        (brs (cdr corner-candidate)))
    (loop for br in brs
          count (valid-arrangment-p grid tl br))))

(defun count-valid-arrangements (grid)
  (loop for corner-candidate in (corner-candidates grid)
        sum (count-valid-arrangements-tree grid corner-candidate)))

(defun count-arrangements (grid)
  (loop for tree in (trees grid)
        sum (count-arrangements-tree grid tree)))

;; => 283
(defun part1 (&optional (grid (lines-to-grid (read-input :format :lines))))
  (count-arrangements grid))

;; => 947
(defun part2 (&optional (grid (lines-to-grid (read-input :format :lines))))
  (+ (count-valid-arrangements grid)
     (count-arrangements grid)))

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
