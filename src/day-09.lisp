(defpackage :day-09
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-09)

(defun load-grid (day)
  (coerce (read-day-file day) 'vector))

(defmacro with-bounds ((grid rows cols) &body spec)
  `(let ((,rows (array-dimension ,grid 0))
         (,cols (array-dimension (aref ,grid 0) 0)))
     ,@spec))

(defun element (grid row col)
  (with-bounds (grid rows cols)
      (if (and (< -1 row rows) (< -1 col cols))
          (aref (aref grid row) col)
          #\#)))`

(defun (setf element) (new-value grid row col)
  (with-bounds (grid rows cols)
    (if (and (< -1 row rows) (< -1 col cols))
        (progn
          (setf (aref (aref grid row) col) new-value)
          new-value)
        (error "~A ~A is not in bounds for setf" row col))))

(defun free-directions (grid row col)
  (let ((above (element grid (1- row) col))
        (below (element grid (1+ row) col))
        (left (element grid row (1- col)))
        (right (element grid row (1+ col)))
        (ret nil))
    (if (member above '(#\. #\| #\F #\7) :test #'char=)
        (push :above ret))

    (if (member below '(#\. #\| #\L #\J) :test #'char=)
        (push :below ret))

    (if (member left '(#\. #\- #\F #\L) :test #'char=)
        (push :left ret))

    (if (member right '(#\. #\- #\7 #\J) :test #'char=)
        (push :right ret))

    (reverse ret)))

(defun free-replacement (grid row col)
  (let ((free-dirs (free-directions grid row col)))
    (if (= 2 (length free-dirs))
        (progn
          (cond ((equal '(:above :below) free-dirs)
                 #\|)
                ((equal '(:left :right) free-dirs)
                 #\-)
                ((equal '(:below :right) free-dirs)
                 #\F)
                ((equal '(:below :left) free-dirs)
                 #\7)
                ((equal '(:above :right) free-dirs)
                 #\L)
                ((equal '(:above :left) free-dirs)
                 #\J)
                (t (error "bad combo of directions"))))
        nil)))

(defparameter *above-connection* '(#\| #\F #\7))
(defparameter *below-connection* '(#\| #\L #\J))
(defparameter *right-connection* '(#\- #\7 #\J))
(defparameter *left-connection* '(#\- #\F #\L))

(defun left (grid row col) (element grid row (1- col)))
(defun right (grid row col) (element grid row (1+ col)))
(defun above (grid row col) (element grid (1- row) col))
(defun below (grid row col) (element grid (1+ row) col))

(defun constrained-replacement (grid row col)
  (cond ((and (member (left grid row col) *left-connection* :test #'char=) 
              (member (right grid row col) *right-connection* :test #'char=))
         #\-)

        ((and (member (above grid row col) *above-connection* :test #'char=)
              (member (below grid row col) *below-connection* :test #'char=))
         #\|)

        ((and (member (right grid row col) *right-connection* :test #'char=)
              (member (below grid row col) *below-connection* :test #'char=))
         #\F)

        ((and (member (right grid row col) *right-connection* :test #'char=)
              (member (above grid row col) *above-connection* :test #'char=))
         #\L)

        ((and (member (above grid row col) *above-connection* :test #'char=)
              (member (left grid row col) *left-connection* :test #'char=))
         #\J)

        ((and (member (left grid row col) *left-connection* :test #'char=)
              (member (below grid row col) *below-connection* :test #'char=))
         #\7)

        (t nil)))

(defun fix-grid-pass (grid func)
  (with-bounds (grid rows cols)
    (loop with changed = nil
          for row from 0 below rows
          do (loop for col from 0 below cols
                   do (if (char= #\. (element grid row col))
                          (let ((rw (funcall func grid row col)))
                            (when rw
                              (setf (element grid row col) rw)
                              (setf changed t)))))
          finally (return (values changed grid)))))
  
(defun fix-grid (grid)
  (loop with changed = t
        while changed
        do (multiple-value-bind (c1 grid1) (fix-grid-pass grid #'free-replacement)
             (multiple-value-bind (c2 grid2) (fix-grid-pass grid1 #'constrained-replacement)
               (setf grid grid2)
               (setf changed (or c1 c2))))
        finally (return grid)))

(defun base-print-time (c)
  (case c
    (#\| 2)
    (#\- 3)
    (#\F 5)
    (#\7 7)
    (#\L 11)
    (#\J 13)
    (otherwise 0)))

(defun actual-print-time (grid row col)
  (* (base-print-time (element grid row col)) (+ 1 row (* 1000 col))))

(defun grid-print-time (grid)
  (loop with rows = (length grid)
        with cols = (length (aref grid 0))
        for row from 0 below rows
        summing (loop for col from 0 below cols
                      summing (actual-print-time grid row col))))

(defun print-result (grid)
  (loop for line across grid
        do (format t "~A~%" line)))

(defun part-1 ()
  (let ((grid (load-grid "09")))
    (grid-print-time (fix-grid grid))))

(defun part-2 ()
  0)
