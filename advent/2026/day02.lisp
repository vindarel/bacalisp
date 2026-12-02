(defpackage :aoc-2026-02
  (:use :cl
   :ciel))

(in-package :aoc-2026-02)

(defparameter *input* "roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv"
  "The instruction: this is just an infinite pattern, lol")

(defparameter *program* "obbvb")

(defun goto-start (&optional (input *input*))
  (subseq input (position #\r input)))

(defun goto-waypoint (waypoint input)
  (let ((pos (position (coerce waypoint 'character) input :start 1)))
    (when pos
      (values (subseq input pos) pos))))

(defun part1 (&optional (program *program*) (input *input*))
  (loop for char across program
        with distance = 0
        do
           (multiple-value-bind (new dist)
               (goto-waypoint char input)
             (setf input new)
             (incf distance dist)
             ;; Add some infinity ahahah:
             (setf input (str:concat input "roygbv"))
             )

        finally (return distance)))

#++ (equal 16 (part1 *program*))
#++ (equal 35 (part1 "vvvvvv"))

#++ (part1 (str:trim (str:from-file "day02.txt")))
;; 3926 o/
