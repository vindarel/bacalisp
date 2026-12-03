
(defpackage :aoc-2026-03
  (:use :cl
   :ciel)) ;; libraries used: str, serapeum:dict

(in-package :aoc-2026-03)

(defparameter *input* "#...#
.....
.....
.....
#...#")

(defparameter *second* ".#..#
.....
.....
.#..#
.....")

(defparameter *two-squares* "#..#
.##.
.##.
#..#")

(defparameter *five-squares* "#.#.#
.....
#.#.#
.....
#.#.#")

(defparameter *30-squares* "#####
#####
#####
#####
#####")

(defvar *width* 0)
(defvar *height* 0)

(defun parse-input (&optional (input *input*) &aux (grid (dict)))
  (loop for line in (str:lines input)
        for i from 0
        do
           (loop for char across line
                 for j from 0
                 do
                    (setf (gethash (cons i j) grid) char))
        finally
           (setf *width* (length line))
           (setf *height* (length (str:lines input))))
  grid)

(defun tree-p (char)
  (when char
    (char-equal #\# char)))

(defun find-other-trees-line (pos &optional (grid (parse-input *input*)))
  "position: a cons (i . j)
  Return: a list of positions (cons cells)."
  (loop for i from (1+ (car pos)) below *width*
        with j = (cdr pos)
        when (tree-p (gethash (cons i j) grid))
          collect (cons i j)))

(defun find-complete-square (pos q &optional (grid (parse-input *input*)))
  "Return: bool"
  (let* ((width (- (car q) (car pos)))
         (i1 (car pos))
         (i2 (car q))
         (j1 (+ (cdr pos) width))
         (j2 (+ (cdr q) width)))
    (and (tree-p (gethash (cons i1 j1) grid))
         (tree-p (gethash (cons i2 j2) grid)))))

(defun walk (&optional (grid (parse-input *input*)) &aux (count 0))
  (maphash (lambda (pos v)
             (when (tree-p v)
               (let ((candidates (find-other-trees-line pos grid)))
                 (when candidates
                   (loop for candidate in candidates
                         if (find-complete-square pos candidate grid)
                           do (incf count))))))
           grid)
  count)

;; shorter
(defun walk (&optional (grid (parse-input *input*)))
  (loop for pos being the hash-key of grid
        when (tree-p (gethash pos grid))
          sum (loop for candidate in (find-other-trees-line pos grid)
                    count (find-complete-square pos candidate grid))))

#++ (equal 30 (walk (parse-input *30-squares*)))

(defun part1 ()
  (walk (parse-input (str:from-file "day03.txt"))))
;; 312 o/

;;
;; part2
;;
;; lazy
