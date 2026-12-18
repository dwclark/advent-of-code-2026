(defpackage :day-10
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-10)

(defmacro with-bounds ((grid rows cols) &body spec)
  `(let ((,rows (array-dimension ,grid 0))
         (,cols (array-dimension (aref ,grid 0) 0)))
     ,@spec))

(defun element (grid row col)
  (with-bounds (grid rows cols)
    (if (and (< -1 row rows) (< -1 col cols))
        (aref (aref grid row) col)
        #\#)))

(defun load-mazes (day)
  (let ((the-list (read-day-file day)))
    (loop with start = 0
          with end = 0
          while end
          collecting (progn
                       (setf end (position "" the-list :start start :test #'string=))
                       (if end
                           (prog1 (coerce (subseq the-list start end) 'vector)
                             (setf start (1+ end)))
                           (coerce (subseq the-list start) 'vector))))))

(defun find-starts (maze)
  (with-bounds (maze rows cols)
    (loop with ret = nil
          for row from 0 below rows
          do (loop for col from 0 below cols
                   do (if (char= #\S (element maze row col))
                          (push (list row col) ret)))
          finally (return (reverse ret)))))

(defun next-neighbors (maze row col visited)
  (loop with ret = nil
        for pair in (list (list (1+ row) col) (list (1- row) col) (list row (1+ col)) (list row (1- col)))
        do (if (and (not (char= #\# (element maze (first pair) (second pair))))
                    (not (gethash pair visited)))
               (push pair ret))
        finally (return ret)))

(defun maze-minimum (maze start-cell)
  (let ((stack nil)
        (visited (make-hash-table :test 'equal)))
    (push (cons 0 start-cell) stack)
    (loop while stack
          do (let ((next (pop stack)))
               (destructuring-bind (cost row col) next
                 (setf (gethash (cdr next) visited) (car next))
                 (if (char= #\@ (element maze row col))
                     (return cost)
                     (loop for neighbor in (next-neighbors maze row col visited)
                           do (push (cons (1+ cost) neighbor) stack)))))
          finally (return nil))))

(defun part-1 ()
  (loop for maze in (load-mazes "10")
        collecting (loop for start-cell in (find-starts maze)
                         summing (maze-minimum maze start-cell)) into costs
        finally (return (reduce #'* costs :initial-value 1))))
                         

(defun part-2 ()
  0)
