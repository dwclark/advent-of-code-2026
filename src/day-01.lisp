(defpackage :day-01
  (:use :cl :alexandria)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-01)

(defun get-grouped ()
  (loop with grouped = (make-hash-table)
        for num in (mapcar #'parse-integer (read-day-file "01"))
        do (setf (gethash num grouped) (1+ (gethash num grouped 0)))
        finally (return (hash-table-alist grouped))))

(defun solve (func)
  (reduce #'* (sort (get-grouped) func :key #'cdr) :key #'car :start 0 :end 3 :initial-value 1))

(defun part-1 ()
  (solve #'>))

(defun part-2 ()
  (solve #'<))
