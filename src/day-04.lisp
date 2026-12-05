(defpackage :day-04
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-04)

(defun load-data ()
  (read-day-file "04"))
        
(defun minimum-size (original)
  (let ((original-size (length original))
        (unique-chars (coerce (remove-if (alexandria:curry #'char= #\?) original) 'list)))
    
    (if (<= (length unique-chars) 1)
        (return-from minimum-size 1))

    (labels ((possible-chars-at (index)
               (if (char= #\? (schar original index))
                   unique-chars
                   (list (schar original index))))
             
             (possible-p (c index size)
               (loop for i from index below (length original) by size
                     do (if (not (or (char= (schar original i) #\?)
                                     (char= (schar original i) c)))
                            (return nil))
                     finally (return t))))
    (loop named buffer-size-loop
          for buffer-size from 1 to original-size
          do (loop named check-buffer
                   for index from 0 below buffer-size
                   do (loop named check-index
                            for c in (possible-chars-at index)
                            do (if (possible-p c index buffer-size)
                                   (return-from check-index))
                            finally (return-from check-buffer))
                   finally (return-from buffer-size-loop buffer-size))))))
               
(defun part-1 ()
  (reduce #'+ (load-data) :key #'minimum-size :initial-value 0))

(defun part-2 ()
  (minimum-size (apply #'concatenate (cons 'string (read-day-file "04")))))
