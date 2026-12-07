
(defpackage :aoc-2026-07
  (:use :cl
   :ciel)) ;; libraries used: str, serapeum:dict

(in-package :aoc-2026-07)

(defparameter *input* "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")

(defun make-node (name &key position relative-position
                         relative-node
                         between-nodes)
  (dict :name name
        :position position
        :relative-position relative-position
        :relative-node relative-node
        :between between-nodes))

(defun name (node)
  (gethash :name node))

(defun pos (node)
  (when node
    (gethash :position node)))

(defun get-node (name)
  (gethash name *nodes*))

(defun parents (node)
  (when node
    (or (mapcar #'get-node (gethash :between node))
        (list (get-node (gethash :relative-node node))))))

(defun between (node)
  (when node
    (mapcar #'get-node (gethash :between node))))

(defun relative-node (node)
  (when node
    (get-node (gethash :relative-node node))))

(defun decidable (node)
  "We DON'T know its position, but we know the node it is relative to, or the two nodes it is in-between."
  (or
   ;; (pos node)
   (pos (relative-node node))
   (and (pos (first (between node)))
        (pos (second (between node))))))

(defparameter *shovel* nil)
(defparameter *nodes* (dict) "All nodes: name -> node (dict)")
(defparameter *world* (dict) "Only interesting nodes.")


(defun parse-line (line)
  (str:match line
    ((name " is at " x "," y)
     (make-node name :position (cons (parse-integer x) (parse-integer y))))
    ((name " is " x "," y " from " to)
     (make-node name :relative-position (cons (parse-integer x) (parse-integer y)) :relative-node to)

     ;; ;; part 2
     ;; (let ((reverse (make-node to
     ;;                           :relative-position (cons (- (parse-integer x)) (- (parse-integer y)))
     ;;                           :relative-node name)))
     ;;   (format t "-- reverse node: ~a~&" reverse))
     )



    ((name " is between " x " and " y)
     (make-node name :between-nodes (list x y)))
    (t
     line)))

(defun parse-input (&optional (input *input*))
  (loop for line in (str:lines input)
        for node = (parse-line line)
        do
           (setf (gethash (name node) *nodes*) node)
        if (equal (name node) "SHOVEL")
          do (setf *shovel* node)
        collect node))

#++ (parse-input)

(defun delimit-world (&aux world (stack (parents *shovel*)))
  "From the shovel, select only the interesting nodes for us."
  (setf *world*
        (loop for s = (pop stack)
              for parents = (parents s)
              if s do
                (pushnew s world)
                (loop for parent in parents
                      do (pushnew parent stack))
              when (null stack)
                return world)))

#++ (delimit-world)

(defun new-pos (node)
  (cond
    ;; ((pos node)
     ;; (format t "nothing to do for ~a~&" (name node)))
    ((relative-node node)
     (let ((relative-pos (pos (relative-node node))))
       (cons
        (+ (car (gethash :relative-position node))
           (car relative-pos))
        (+ (cdr (gethash :relative-position node))
           (cdr relative-pos)))))
    ((between node)
     (let* ((pos-a (pos (first (between node))))
            (pos-b (pos (second (between node))))
            (max-x (max (car pos-a) (car pos-b)))
            (min-x (min (car pos-a) (car pos-b)))
            (max-y (max (cdr pos-a) (cdr pos-b)))
            (min-y (min (cdr pos-a) (cdr pos-b))))
       (cons
        (+ min-x
           (/ (- max-x min-x) 2))
        (+ min-y
           (/ (- max-y min-y) 2))
        )))
    (t
     (error "todo: we have no information to compute the new position."))))

(defun find-decidable (&optional (world *world*))
  "Find newly decidable node positions and set it."
  (loop for node in world
        when (and (not (pos node)) (decidable node))
          do (format t "now decidable: ~s~&" node)
             (setf (gethash :position node)
                   (new-pos node))
             (format t "pos-> ~a~&" node)))

(defun part1 (&optional (input *input*))
  "Loop until we don't have new positions to set, and then get the shovel position."
  (parse-input input)
  (delimit-world)
  (loop for res = (find-decidable)
        while res)
  (setf (gethash :position *shovel*)
        (new-pos *shovel*))
  (format t "~a,~a" (car (pos *shovel*)) (cdr (pos *shovel*)))
  (pos *shovel*))

#++ (part1 (str:trim (str:from-file "day07.txt")))
;; 19882,18885 o/

;;; Part 2
;;;
;;; Nodes on the right side have no entry on the left side.
;;; todo:
;;; - reverse the graph?
;;; - walk the map, build the reverse entries, re-delimit the world, find?
;;;
;;; => folks talk about linear algebra.
;;; "It turns out that many of the clues related to X are all "between" clues, these need to be solved simultaneously."
;;;

(defun make-reverse-node (node)
  ;; build with a graph, we might not know the pos of the relative node.
  ;; reverse
  (make-node (name (relative-node node))
             :relative-position
             (cons
              (- (car (pos (relative-node node))))
              (- (cdr (pos (relative-node node)))))))

;; Always a missing one?!
(defun build-missing-relations ()
  (loop for name being the :hash-key :of *nodes*
        for node = (gethash name *nodes*)
        if (and (relative-node node)
                (not (get-node (relative-node node))))
          do (let ((reverse (make-reverse-node node)))
               (setf (gethash (name reverse) *nodes*)
                     reverse))
             (format t "-- reverse node: ~a~&" (get-node (name (relative-node node))))
  ))

(defun part2 (&optional (input *input*))
  (parse-input input)

  ;; New starting point:
  (setf *shovel* (parse-line "X is -7,+216 from NP"))
  ;; (setf *shovel* (parse-line "NP is +7,-216 from WTRPVS"))

  (delimit-world)

  (build-missing-relations)

  (loop for res = (find-decidable) while res)
  (new-pos *shovel*)
  )
