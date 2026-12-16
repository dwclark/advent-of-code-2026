(defpackage :day-08
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-08)

(defun password-extend (seed start length)
  (let ((password (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
    (labels ((append-string (str)
               (loop for c across str
                     do (vector-push-extend c password))))
      (append-string seed)
      (loop with i = 0
            while (< (fill-pointer password) (+ start length))
            do (append-string (reverse (subseq password i (+ i (incf i)))))))
    password))

(defun part-1 ()
  (let* ((seed "njdpgsrw")
         (start 1342)
         (length 16)
         (password (password-extend seed start length)))
    (subseq password (1- start) (+ (1- start) length))))

(defun find-step (index seed-length)
  (labels ((iter (step length)
             (if (<= index length)
                 (list step length)
                 (iter (1+ step) (+ 1 step length)))))
    (iter 0 seed-length)))

(defun find-nth (original-index seed)
  (let ((seed-length (length seed)))
    (labels ((iter (index)
               (if (<= index seed-length)
                   (aref seed (1- index))
                   (destructuring-bind (step length) (find-step index seed-length)
                     (iter (+ step (- length index)))))))
      (iter original-index))))

(defun part-2 ()
  (loop with seed = "njdpgsrw"
        with str = (make-string 16)
        with bottom = 100000000001342
        with index = -1
        for n from bottom below (+ 16 bottom)
        do (setf (aref str (incf index)) (find-nth n seed))
        finally (return str)))
