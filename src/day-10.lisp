(defpackage :day-10
  (:use :cl)
  (:import-from :utils #:read-day-file #:cons+)
  (:import-from :cl-heap #:fibonacci-heap #:add-to-heap #:pop-heap #:is-empty-heap-p #:decrease-key)
  (:import-from :split-sequence #:split-sequence)
  (:import-from :alexandria #:rcurry)
  (:export #:part-1 #:part-2))

(in-package :day-10)

(defparameter *deltas* '((1 . 0) (-1 . 0) (0 . 1) (0 . -1)))

(defun load-maze-info (day)
  (let ((list-mazes (split-sequence "" (read-day-file day) :test #'string=)))
    (flet ((parse-maze (the-list)
             (loop with maze = (make-hash-table :test 'equal)
                   with starts = nil
                   for row from 0 below (length the-list)
                   do (loop with line = (nth row the-list)
                            for col from 0 below (length line)
                            do (let ((c (char line col))
                                     (cell (cons row col)))
                                 (when (not (char= #\# c))
                                   (setf (gethash cell maze) c)
                                   (if (char= #\@ c)
                                       (push cell starts)))))
                   finally (return (list (reverse starts) maze)))))
      (mapcar #'parse-maze list-mazes))))

(defun single-solution (maze start answers)
  (let ((visited (make-hash-table :test #'equal))
        (queue (make-instance 'fibonacci-heap :key #'car)))
    (add-to-heap queue (list 0 start))
    (loop while (not (is-empty-heap-p queue))
          do (destructuring-bind (cost cell) (pop-heap queue)
               (setf (gethash cell visited) t)
               (if (char= #\S (gethash cell maze))
                   (progn
                     (setf (gethash start answers) cost)
                     (return-from single-solution cost)))
               (loop for delta in *deltas*
                     do (let ((next (cons+ delta cell)))
                          (if (and (gethash next maze)
                                   (not (gethash next visited)))
                              (add-to-heap queue (list (1+ cost) next))))))
          finally (return nil))))

(defun all-single-solutions (maze)
  (let ((answers (make-hash-table :test #'equal)))
    (loop for start being the hash-keys in maze
          do (single-solution maze start answers)
          finally (return answers))))

(defun full-info (maze-info)
  (mapcar #'(lambda (info)
              (list (first info) (second info) (all-single-solutions (second info))))
          maze-info))

(defun part-1 ()
  (let* ((maze-info (load-maze-info "10"))
         (full-info (full-info maze-info)))
    (reduce #'* (mapcar #'(lambda (full)
                            (destructuring-bind (starts maze answers) full
                              (loop for start in starts
                                    summing (gethash start answers))))
                        full-info))))

(defun grouped-solution (starts maze single-answers)
    (let ((visited (make-hash-table :test #'equal))
          (queue (make-instance 'fibonacci-heap :key #'car))
          (distance (rcurry #'gethash single-answers)))
      (labels ((heuristic-cost (cells)
                 (apply #'max (mapcar distance cells)))
               (at-goals (cells)
                 (every #'(lambda (cell)
                            (= 0 (gethash cell single-answers)))
                        cells))
               (next-cell (old delta)
                 (let ((new (cons+ old delta)))
                   (if (gethash new maze)
                       new
                       old))))
        
        (add-to-heap queue (cons (heuristic-cost starts) (cons 0 starts)))
        (loop while (not (is-empty-heap-p queue))
              do (destructuring-bind (h-cost cost &rest cells) (pop-heap queue)
                   (if (at-goals cells)
                       (return-from grouped-solution cost))
                   
                   (setf (gethash cells visited) t)
                   (loop for delta in *deltas*
                         do (let ((new (mapcar #'(lambda (cell) (next-cell cell delta)) cells)))
                              (if (not (gethash new visited))
                                  (add-to-heap queue (cons (+ 1 cost (heuristic-cost new)) (cons (1+ cost) new)))))))))))
                         
(defun part-2 ()
  (let* ((maze-info (load-maze-info "10"))
         (full-info (full-info maze-info)))
    (loop for (starts maze single-answers) in full-info
          collecting (grouped-solution starts maze single-answers) into solutions
          finally (return (reduce #'* solutions :initial-value 1)))))
