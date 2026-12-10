(uiop:define-package :aoc-26/day09
  (:use :cl :aoc-26/utils)
  (:documentation "-- Day 9: Peaceful Parlor ---"))

(in-package :aoc-26/day09)

(defun linkages (char allowed)
  (cond
    ((member char allowed :test #'char=) :Y)
    ((char= char #\.) :ANY)
    (t :N)))

(defun shape-connecting (u d l r)
  "The trace that connects in the two directions that are true."
  (cond ((and u d) #\|)
        ((and l r) #\-)
        ((and d r) #\F)
        ((and d l) #\7)
        ((and u r) #\L)
        ((and u l) #\J)))

(defun repair-neighbourhood (n)
  (let* ((val (neighbourhood-value n))
         (l (linkages (neighbourhood-left n) '(#\- #\F #\L)))
         (r (linkages (neighbourhood-right n) '(#\- #\7 #\J)))
         (u (linkages (neighbourhood-up n) '(#\| #\7 #\F)))
         (d (linkages (neighbourhood-down n) '(#\| #\J #\L)))
         (links (list u d l r)))
    (cond
      ((char/= #\. val) val)
      ;; Two neighbours - join them.
      ((= 2 (count :Y links))
       (apply #'shape-connecting (mapcar (lambda (link) (eq link :Y)) links)))
      ;; Only two directions possible - use both.
      ((= 2 (- 4 (count :N links)))
       (apply #'shape-connecting (mapcar (lambda (link) (not (eq link :N))) links)))
      (t val))))

(defun base-time (char)
  "The microseconds to print one trace, or 0 for an obstruction or a damaged trace."
  (case char
    (#\| 2)
    (#\- 3)
    (#\F 5)
    (#\7 7)
    (#\L 11)
    (#\J 13)
    (t 0)))

(defun repair-time (grid)
  (loop for row below (grid-rows grid)
        sum (loop for col below (grid-cols grid)
                  sum (* (base-time (aref grid row col))
                         (+ 1 row (* 1000 col))))))

;; => 8072985006
(defun part1 (&optional (board (lines-to-grid (read-input :format :lines))))
  (repair-time (fixpoint (lambda (grid)
                           (map-neighbourhoods #'repair-neighbourhood grid :default #\#))
                         board
                         :test #'grid=)))

;; =>
(defun part2 (&optional (board (lines-to-grid (read-input :format :lines))))
  board)

;; => 290521 (part1)
;; => 662985 (part2)
(defparameter *ex1* '("...#.."
                      "......"
                      "F...F."
                      "L..7.."
                      "......"
                      "...#.."))

;; (repair-time (lines-to-grid *ex2*)) => 50104
(defparameter *ex2* '("F-7"
                      "|#|"
                      "L-J"))

;; => 1853455 (part1)
;; => 2663193 (part2)
(defparameter *ex3* '(".........."
                      ".|.F..|..."
                      "..|....-.."
                      "...L.F-..J"
                      "L...#...-."
                      ".....-...|"
                      "..7#L..|.."
                      "|........."
                      "..||..-.-."
                      ".........."))
