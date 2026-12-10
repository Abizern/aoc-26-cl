(uiop:define-package :aoc-26/day10
  (:use :cl :aoc-26/utils)
  (:import-from :cl-ppcre #:split)
  (:documentation "--- Day 10: Icy Expanse ---"))

(in-package :aoc-26/day10)

(defun parse-input (input)
  (mapcar (lambda (substring)
            (lines-to-grid (split "\\n" substring)))
          (split "\\n\\n" input)))

(defun valid-neighbours (grid pos)
  (loop for cell in (cell-neighbours grid pos :diagonals nil)
        when (member (cell-value grid cell) '(#\. #\S))
          collect cell))

(defun bfs (grid robot)
  "The number of steps from ROBOT, a (ROW . COL) cons, to the nearest shelter."
  (let ((visited (make-hash-table :test #'equal)))
    (setf (gethash robot visited) t)
    (loop for steps from 0
          for frontier = (list robot) then next
          for next = (loop for pos in frontier
                           nconc (loop for new in (valid-neighbours grid pos)
                                       unless (gethash new visited)
                                         do (setf (gethash new visited) t)
                                         and collect new))
          when (some (lambda (cell) (char= #\S (cell-value grid cell))) frontier)
            return steps
          when (null frontier)
            return nil)))

(defun generate-states (grids)
  (loop for grid in grids
        for robots = (cells-matching grid (lambda (char) (char= char #\@)))
        collect (make-state :robots robots :grid grid :steps 0)))

(defun parse-states (input)
  (mapcar #'generate-states (parse-input input)))

;; => 35693199360
(defun part1 (&optional (input (parse-input (read-input))))
  (reduce #'* (loop for grid in input
                    collect (minimum-steps grid))))

;; =>
(defun part2 (&optional (input (parse-input (read-input))))
  input)

;; Development

;; => 48384 (part1 28 * 36 * 48)
;; => 11424 (part2 21 * 16 * 34)
(defparameter *ex1*
  "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################")
