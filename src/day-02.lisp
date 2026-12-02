(defpackage :day-02
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-02)

(defparameter *pattern* "roygbv")

(defun load-program ()
  (first (read-day-file "02")))

(defun find-next (c index)
  (let ((moves 0)
        (current-index index))
    (labels ((next-index ()
               (incf moves)
               (if (< (1+ current-index) (length *pattern*))
                   (incf current-index)
                   (setf current-index 0))))
      (loop while (not (char= (schar *pattern* (next-index)) c))
            finally (return (values current-index moves))))))

(defun part-1 ()
  (loop with total = 0
        with index = 0
        for c across (load-program)
        do (multiple-value-bind (next moves) (find-next c index)
             (incf total moves)
             (setf index next))
        finally (return total)))

(defun part-2 ()
  (let ((map (loop with map = (make-hash-table)
                   for c across (load-program)
                   do (setf (gethash c map) (1+ (gethash c map 0)))
                   finally (return map))))
    (loop with total = 0
          with index = 0
          while (< 0 (hash-table-count map))
          do (loop named inner
                   for i from 6 above 0
                   do (let* ((try-index (mod (+ index i) 6))
                             (c (schar *pattern* try-index))
                             (remaining (gethash c map)))
                        (if remaining
                            (progn
                              (incf total i)
                              (setf index try-index)
                              (decf remaining)
                              (if (/= 0 remaining)
                                  (setf (gethash c map) remaining)
                                  (remhash c map))
                              (return-from inner)))))
             finally (return total))))
    
