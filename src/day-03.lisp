(defpackage :day-03
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-03)

(defun load-grid (the-list)
  (loop with grid = (make-hash-table :test 'equal)
        with rows = (length the-list)
        with cols = (length (car the-list))
        for str in the-list
        for row from 0 below rows
        do (loop for c across str
                 for col from 0 below cols
                 do (if (char= #\# c)
                        (setf (gethash (cons row col) grid) t)))
        finally (return (values rows cols grid))))

(defun part-1 ()
  (multiple-value-bind (rows cols grid) (load-grid (read-day-file "03"))
    (loop with num-squares = 0
          for row from 0 below rows
          do (loop for col from 0 below cols
                   do (let ((lu-point (cons row col)))
                        (if (gethash lu-point grid)
                            (loop for r-col from (1+ col) below cols
                                  do (let ((ru-point (cons row r-col))
                                           (side-length (- r-col col)))
                                       (if (and (gethash ru-point grid)
                                                (gethash (cons (+ row side-length) col) grid)
                                                (gethash (cons (+ row side-length) r-col) grid))
                                           (incf num-squares)))))))
             finally (return num-squares))
    ))

(defun count-all-squares (ul-row ul-col rows cols grid)
  (loop with num-squares = 0
        for row from ul-row below rows
        do (loop for col from (1+ ul-col) below cols
                 do (if (gethash (cons row col) grid)
                        (let ((down-by (- col ul-col))
                              (left-by (- row ul-row)))
                          (if (and (gethash (cons (+ row down-by) (- col left-by)) grid)
                                   (gethash (cons (+ ul-row down-by) (- ul-col left-by)) grid))
                              (incf num-squares)))))
        finally (return num-squares)))
                                                    

(defun part-2 ()
  (multiple-value-bind (rows cols grid) (load-grid (read-day-file "03"))
    (loop with num-squares = 0
          for row from 0 below rows
          do (loop for col from 0 below cols
                   do (let ((lu-point (cons row col)))
                        (if (gethash lu-point grid)
                            (incf num-squares (count-all-squares row col rows cols grid)))))
          finally (return num-squares))))

