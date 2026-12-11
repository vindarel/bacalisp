
(defpackage :aoc-2026-11
  (:use :cl
   :ciel)) ;; libraries used: str, alexandria

(in-package :aoc-2026-11)

#|

This time, use code-is-data-is-code.

|#

(defparameter *input* "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359")

(defvar *acc* 2026
  "Using a let with eval doesn't work, eval uses the null lexenv.
   We must use defvar to create a 'special' variable (not defparameter), we could use progv.")

(defun parse-line (line &aux code)
  "Produce a Lisp expression that can be eval'ed with EVAL.

    (parse-line \"acc = acc + -8 if acc > 1554\")
    =>
    (WHEN (> *ACC* 1554) (+ *ACC* -8)) "
  (let ((parts (str:split "if" line)))
    (str:match (str:trim (first parts))
      (("acc = " nb " " sign " acc")
       (setf code
             ;; symbolicate: transform ">" to the symbol >
             `(,(alexandria:symbolicate sign) ,(parse-integer nb) *acc*)))
      (("acc = acc " sign " " nb)
       (setf code
             `(,(alexandria:symbolicate sign) *acc* ,(parse-integer nb))))
      (t
       (error "unknown acc part: ~a" (first parts))))

    (when (second parts)
      (str:match (str:trim (second parts))
        (("acc " sign " " nb)
         (setf code
               `(when (,(alexandria:symbolicate sign) *acc* ,(parse-integer nb))
                  ,code)))
        (t
         (error "unknown if part: ~a" (second parts)))))

    code))

#++ (mapcar #'parse-line (str:lines *input*))


(defun parse-input (&optional (input *input*) (acc 2026))
  (setf *acc* acc)
  (loop for line in (str:lines input)
        for code = (parse-line line)
        for res = (eval code)
        if res
          ;; beware of nulls.
          ;; Improvement: generate IFs instead of WHENs and always return a value.
          do (setf *acc* res))
  *acc*)


#++ (parse-input *input* 2026)
;; 3545

#++ (parse-input (str:from-file "day11.txt") 2026)
;; 5680816 o/

;;;
;;; part 2
;;;
;;; wake up and understand the instructions…
;;;
;;; prolly about ranges and splitting them depending on the conditions.
