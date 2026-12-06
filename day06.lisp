(uiop:define-package :aoc-26/day06
  (:use :cl :aoc-26/utils)
  (:import-from :cl-ppcre #:all-matches-as-strings)
  (:documentation "--- Day 6: Obscured Airfield ---"))

(in-package :aoc-26/day06)

(defun parse-line (line)
  (mapcar #'parse-integer (all-matches-as-strings "\\d+" line)))

(defun parse-input (lines)
  (let ((numbers (mapcar #'parse-line lines))
        (nodes (make-hash-table)))
    (loop for (head . tails) in numbers
          do (loop for tail in tails
                   do (push tail (gethash head nodes '()))
                      (push head (gethash tail nodes '()))))
    nodes))

(defun multi-intersection (lists &key (test #'eql))
  (if (null lists)
      nil
      (reduce (lambda (l1 l2) (intersection l1 l2 :test test))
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

(defun build-distances (nodes corner)
  (let ((distances (make-hash-table))
        (queue (make-queue)))
    (setf (gethash corner distances) 0)
    (enqueue corner queue)
    (loop until (queue-empty-p queue)
          do (let* ((node (dequeue queue))
                    (depth (gethash node distances)))
               (dolist (nbr (gethash node nodes))
                 (unless (gethash nbr distances)
                   (setf (gethash nbr distances) (1+ depth))
                   (enqueue nbr queue)))))
    distances))

(defun coords (from-a from-b m)
  (let ((r (/ (- (+ from-a from-b) m) 2))
        (c (/ (+ (- from-a from-b) m) 2)))
    (list r c)))

(defun transform (point orientation)
  (destructuring-bind (a b) point
    (let ((p (if (>= orientation 4) (list b a) (list a b))))
      (dotimes (i (mod orientation 4) p)
        (setf p (list (second p) (- (first p))))))))

(defun format-point (point)
  (format nil "~{~a~^,~}" point))

(defun check-orientation (orientation locals targets)
  (let ((offset (mapcar #'- (first targets) (transform (first locals) orientation))))
    (when (every (lambda (local target)
                   (equal target (mapcar #'+ (transform local orientation) offset)))
                 (rest locals)
                 (rest targets))
      offset)))

;; => 1352
(defun part1 (&optional (nodes (parse-input (read-input :format :lines))))
  (let* ((corners (get-corners nodes))
         (any-diagonal (walk-diagonal nodes (first corners)))
         (other-diagonal (walk-diagonal nodes (first (set-difference corners any-diagonal)))))
    (first (intersection any-diagonal other-diagonal))))

;; => 34,55
(defun part2 (&optional (nodes (parse-input (read-input :format :lines)))
                (p1 '(47 30))
                (p2 '(29 59))
                (p3 '(56 35))
                (target 2026))
  (let* ((m (1- (floor (sqrt (hash-table-count nodes)))))
         (corners (get-corners nodes))
         (a-corner (first corners))
         (a-distances (build-distances nodes a-corner))
         (b-corner (loop for c in (cdr corners)
                         when (= m (gethash c a-distances))
                           do (return c)))
         (b-distances (build-distances nodes b-corner))
         (cand1 (coords (gethash 1 a-distances) (gethash 1 b-distances) m))
         (cand2 (coords (gethash 2 a-distances) (gethash 2 b-distances) m))
         (cand3 (coords (gethash 3 a-distances) (gethash 3 b-distances) m))
         (cand-target (coords (gethash target a-distances) (gethash target b-distances) m)))
    (loop for orientation below 8
          for offset = (check-orientation orientation
                                          (list cand1 cand2 cand3)
                                          (list p1 p2 p3))
          when offset
            return (format-point (mapcar #'+ (transform cand-target orientation) offset)))))

;;; Development

;; => 6 for part1
(defparameter *ex1* '("7-8"
                      "6-9,8"
                      "1-4,6"
                      "5-7,6,2"
                      "9-2,4"
                      "3-1"
                      "8-3"))

;; => 12,22 for part2
(defun check-part2 ()
  (part2 (parse-input *ex1*) '(11 20) '(10 22) '(12 20) 7))
