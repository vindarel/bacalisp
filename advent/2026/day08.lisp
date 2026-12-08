
(defpackage :aoc-2026-08
  (:use :cl
   :ciel)) ;; libraries used: str, metabang-bind (let binding)

(in-package :aoc-2026-08)

(defparameter *input* "Seed: abcde
Password start: 60
Password length: 8")

(defun parse-input (&optional (input *input*))
  (loop for line in (str:lines input)
        collect
        (str:match line
          (("Seed: " seed)
           seed)
          (("Password start: " pass)
           (parse-integer pass))
          (("Password length: " len)
           (parse-integer len)))))

(defun expand (seed pass-start pass-len)
  (loop with s = seed
        for n = 1 then (incf n)
        for sub = (subseq s (1- n) (1- (* 2 n)))
        do
           (format t "s: ~a n: ~a sub: ~a~&" s n (reverse sub))
           (setf s (str:concat s (reverse sub)))
        if (>= (length s)
               (+ pass-start pass-len))
          return (subseq s (1- pass-start) (1- (+ pass-start pass-len)))))

(defun part1 (&optional (input *input*))
  (bind (((seed start len) (parse-input input)))
         ;; ^^ bind elements of this list from this list
    (expand seed start len)))

;;++ (part1 (str:from-file "day08.txt"))
;; # hbcqvrhdnhbnvrhb o/

;;;
;;; What surprise are we getting for part 2…
;;;

(defun part2 (&optional (input *input*))
  (bind (((seed start len) (parse-input input)))
    (expand2 seed (* 100000000000000 start) len)))

;;++ (part2 (str:from-file "day08.txt"))



#|
part1:

s: abcde n: 1 sub: a
s: abcdea n: 2 sub: cb
s: abcdeacb n: 3 sub: edc
s: abcdeacbedc n: 4 sub: caed
s: abcdeacbedccaed n: 5 sub: ebcae
s: abcdeacbedccaedebcae n: 6 sub: cdebca
s: abcdeacbedccaedebcaecdebca n: 7 sub: accdebc
s: abcdeacbedccaedebcaecdebcaaccdebc n: 8 sub: deaccdeb
s: abcdeacbedccaedebcaecdebcaaccdebcdeaccdeb n: 9 sub: bedeaccde
s: abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccde n: 10 sub: acbedeaccd
s: abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccd n: 11 sub: ceacbedeacc
"dceacbed"

part 2

https://oldbytes.space/@psf/117749649307418356

> This implementation is mostly brute-force, taking advantage of the fact that the "input-cursor" moves linearly while the "output-cursor" moves quadratically.  So instead of building the entire N ~= 100000000000000 character password, you only need to build ~ sqrt N characters at the head of the password to perform the last copy that would overlay the target location.  N is one hundred quadrillion (which doesn't fit a reasonable computer's memory) but sqrt N is about ten million (which does).  I had to bump up SBCL's --dynamic-space-size though!

All the string concatenations are sloooooow.  This would be a good target for optimization.  I haven't done any profiling or declaim-optimize-speed or anything like that.  I'm sure there is a closed-form solution, or failing that I'm sure there's a solution that identifies a repeating pattern in the output string to avoid building the whole thing, but haha cpu go brr got the job done.

https://gitlab.cs.washington.edu/fidelp/advent-of-code-2026/-/blob/master/08.lisp

---

https://old.reddit.com/r/adventofcode/comments/1yfoqla/2026_day_8_solutions/

|#

(defun expand2 (seed pass-start pass-len)
  ;; nooooooooooooooo
  (loop with s = seed
        with target-min-length = (+ pass-start pass-len)
        with len-s = (length s)
        for n = 0 then (incf n)
        for sub = (subseq s
                          0
                          (1+ n))

        do
           (format t "s: ~a n: ~a sub: ~a len: ~a~&" s (1+ n) (reverse sub) len-s)
           (setf s (str:concat s (reverse sub)))
           ;; chop s:
           (setf s (subseq s 1))
           (incf len-s)
        if (>= len-s
               target-min-length)
          return s))
