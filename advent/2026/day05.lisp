
(defpackage :aoc-2026-05
  (:use :cl
   :ciel)) ;; libraries used: str, serapeum:dict, alexandria:map-permutations, arrow macro ->

(in-package :aoc-2026-05)

(defparameter *input* "[9] [*9] [/2] [1->9] [oct] [bksp]")

(defclass button ()
  ((digit :initarg :digit :initform nil
          :accessor digit)))

(defmethod print-object ((obj button) stream)
  (print-unreadable-object (obj stream :type t)
    (format stream "nb: ~s" (digit obj))))

(defclass not-pressed (button)
  ())

(defclass append-button (button)
  ())

(defclass multiply-button (button)
  ())

(defclass divide-button (button)
  ())

(defclass replace-button (button)
  ((target :initarg :target :initform nil
           :accessor target)))

(defmethod print-object ((obj replace-button) stream)
  (print-unreadable-object (obj stream :type t)
    (format stream "nb: ~s -> ~s" (digit obj) (target obj))))

(defclass octal-button (button)
  ())

(defclass bksp-button (button)
  ())

(defun char-numberp (char)
  (<= 48 ;; 0
      (char-code char)
      57 ;; 9
      ))

(defun parse-button (s)
  ;; I felt like writing a lil' parser…
  ;; using ppcre to catch numbers would be shorter
  ;; or just take a substring, there are only 1-digit numbers lol.
  (loop for char across s
        for button = nil
        with nb
        with nb2
        with on-digit-2 = nil
        do
           (cond
             ((str:containsp "oct" s)
              (setf button (make-instance 'octal-button))
              (return button))
             ((str:containsp "bksp" s)
              (setf button (make-instance 'bksp-button))
              (return button))
             ((str:containsp "->" s)
              (setf button (make-instance 'replace-button)))
             ((str:containsp "*" s)
              (setf button (make-instance 'multiply-button)))
             ((str:containsp "/" s)
              (setf button (make-instance 'divide-button)))
             (t
              (setf button (make-instance 'append-button)))
             )
           (cond
             ((char-numberp char)
              (if on-digit-2
                  (push char nb2)
                  (push char nb)))
             ((equal char #\-)
              (setf on-digit-2 t)))
        finally
           (when nb
             (setf (digit button) (reverse (coerce nb 'string))))
           (when nb2
             (setf (target button) (reverse (coerce nb2 'string))))
           (return button)
        ))


(defun parse-input (&optional (input *input*))
  (->> input
    (str:split " ")
    (mapcar #'parse-button)))

(defun add-noop-button (inputs)
  "We add this noop, so we can get permutations of exactly 3 to include 'at most 3 permutations'."
  (push (make-instance 'not-pressed) inputs))

(defparameter *display* "0")
(defparameter *display* "118")

(defmacro with-display ((s) &body body)
  "The top-level display is OK for devel, but use the macro to isolate it with other runs."
  (check-type s string)
  `(let ((*display* ,s))
     ,@body))

(defun to-octal (s)
  (let ((nb (parse-integer s)))
    (format nil "~o" nb)))

(defmethod op (not-pressed)
  *display*)

(defmethod op ((obj append-button))
  (cond
    ((equal "0" *display*)
     (setf *display* (digit obj)))
    (t
     (setf *display* (str:concat *display* (digit obj))))))

(defmethod op ((obj multiply-button))
  (cond
    ((equal "0" *display*)
     "0")
    (t
     (let ((nb (parse-integer (digit obj)))
           (display (parse-integer *display*)))
       (setf *display*
             (princ-to-string (* nb display)))))))

(defmethod op ((obj divide-button))
  (cond
    ((equal "0" *display*)
     "0")
    (t
     (let ((nb (parse-integer (digit obj)))
           (display (parse-integer *display*)))
       (setf *display*
             (princ-to-string (floor display nb)))))))

(defmethod op ((obj replace-button))
  (cond
    ((equal "0" *display*)
     (setf *display* (target obj)))
    (t
     (setf *display*
           (str:replace-all (digit obj) (target obj) *display*)))))

(defmethod op ((obj octal-button))
  (cond
    ((equal "0" *display*)
     "0")
    (t
     (setf *display* (to-octal *display*)))))

(defmethod op ((obj bksp-button))
  (cond
    ((equal "0" *display*)
     "0")
    ((= 1 (length *display*))
     (setf *display* "0"))
    (t
     (setf *display* (subseq *display* 0 (1- (length *display*)))))))

(defun push-buttons (buttons)
  (mapcar #'op buttons))

(defun duplicate-buttons (buttons &key (n 3) &aux res)
  "To really get all permutations, we need 3 times each button."
  (loop for btn in buttons
        collect (dotimes (i n)
                  (push btn res)))
  (reverse res))


(defun permutations (&optional (input *input*) (n 3))
  (let ((res))
    (alexandria:map-permutations (lambda (btns)
                                   (with-display ("0")
                                     (push-buttons btns)
                                     (pushnew *display* res :test #'equal)))
                                 (duplicate-buttons
                                  (add-noop-button
                                   (parse-input input)))
                                 :length n)
    (sort (mapcar #'parse-integer res) #'<)))

(defun part1 (&optional (input *input*))
  (apply #'+ (permutations (str:trim input))))

#++ (equal 4268 (part1))

#+ciel
(part1 (str:from-file "day05.txt"))
;; 24359 o/

;; part 2

#+part2
(defun push-buttons (buttons)
  (loop for btn in buttons
        for display = *display*
        do (op btn)
           (when (> (length *display*) 4)
             (setf *display* display)
             (return *display*))
        finally (return *display*)))

(defun part2 (&optional (input *input*))
  (apply #'+ (permutations (str:trim input) 9)))

;; brute force isn't fast, we need caching / to think.

#++
(alexandria:count-permutations (length
                                (duplicate-buttons (add-noop-button (parse-input))
                                                   :n 9)))
;; 1982608315404440064116146708361898137544773690227268628106279599612729753600000000000000
;; wat?
