(defpackage :day-11
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-11)

(declaim (optimize (debug 3) (speed 0) (safety 3)))

(defun load-program (day)
  (loop for line in (read-day-file day)
        collecting (read-from-string (concatenate 'string "(" line ")"))))

(defun make-conditional (instruction)
  (destructuring-bind (var assign op1 op op2 the-if cond-var cond-op cond-val) instruction
    (let ((to-eval `(lambda (val)
                      (if (,cond-op val ,cond-val)
                          (,op ,(if (numberp op1) op1 'val) ,(if (numberp op2) op2 'val))
                          val))))
      (eval to-eval))))

(defun make-unconditional (instruction)
  (destructuring-bind (var assign op1 op op2) instruction
    (let ((to-eval `(lambda (val)
                      (,op ,(if (numberp op1) op1 'val) ,(if (numberp op2) op2 'val))))) 
      (eval to-eval))))

(defun to-instructions (program)
  (loop for instruction in program
        collecting (if (find 'IF instruction)
                       (make-conditional instruction)
                       (make-unconditional instruction))))

(defun part-1 ()
  (let ((acc 2026))
    (loop for func in (to-instructions (load-program "11"))
          do (setf acc (funcall func acc))
          finally (return acc))))

(defun part-2 ()
  0)
