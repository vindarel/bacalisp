#++
(ql:quickload '("str" "serapeum" "alexandria"))

(defpackage :2026-01
  (:use :cl)
  (:import-from :serapeum
                :dict))

(in-package :2026-01)

;; Nice (readable, showing content) hash-table representations.
(serapeum:toggle-pretty-print-hash-table)

(defparameter *input* "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
")

(defun parse-input (&optional (input *input*))
  (mapcar #'parse-integer (str:lines (str:trim input))))

(defun compute-occurrences (&optional (input *input*) &aux (occurences (dict)))
  "Return a hash-table: for each number of the list, count its occurrences."
  ;; there's serapeum:frequencies of course! Also returns a HT.
  (loop for nb in (parse-input input)
        do (incf (gethash nb occurences 0)))
  occurences)

(defun find-most-common (occurences &key (n 3) (sort-order #'>))
  "Return the 3 most comment numbers.

  Transform our hash-table to an alist, sort, take 3."
  ;; /u/argentcorvid: there's serapeum:bestn (which is serapeum:take + sort but faster)
  (mapcar #'car
          (subseq
           (sort (alexandria:hash-table-alist occurences)
                 sort-order
                 :key #'cdr)
           0 n)))

(defun solve (&optional (input *input*))
  (apply #'* (find-most-common (compute-occurrences input))))

;; 186276

#++
(solve (str:from-file "day01.txt"))

#++
;; 20065374 o/

(defun part2 (&optional (input *input*))
  (apply #'* (find-most-common (compute-occurrences input) :sort-order #'<)))

#++
(part2 (str:from-file "day01.txt"))
