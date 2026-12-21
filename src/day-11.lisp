(defpackage :day-11
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:import-from :alexandria #:flatten)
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

(defun execute-program (funcs acc)
  (loop for func in funcs
        do (setf acc (funcall func acc))
        finally (return acc)))

(defun part-1 ()
  (let ((acc 2026))
    (loop for func in (to-instructions (load-program "11"))
          do (setf acc (funcall func acc))
          finally (return acc))))

(defun make-compute-opposite (instruction)
  (destructuring-bind (acc assign operand1 op operand2) instruction
    (if (eq '+ op)
        (eval `(lambda (acc)
                 (- acc ,operand2)))
        (eval `(lambda (acc)
                 (- ,operand1 acc))))))

(defun make-predicate (instruction)
  (destructuring-bind (ifexp acc op number) instruction
    (eval `(lambda (acc)
             (,op acc ,number)))))

(defun satisfying (compute predicate so-far)
  ;; only two ways a number can be kept
  ;; 1: it already does NOT satify the predicate
  ;; 2: after applying the compute it DOES satisfy the predicate
  (loop with keeping = (make-array (array-dimension so-far 0) :adjustable t :fill-pointer 0)
        with already = (make-hash-table)
        for num across so-far
        do (if (and (not (funcall predicate num))
                    (not (gethash num already)))
               (progn
                 (vector-push-extend num keeping)
                 (setf (gethash num already) t)))
           
           (let ((computed (funcall compute num)))
             (if (and (funcall predicate computed)
                      (not (gethash computed already)))
                 (progn
                   (vector-push-extend computed keeping)
                   (setf (gethash num already) t))))
           
        finally (return keeping)))

(defun reverse-instructions (instructions nums)
  ;; optimized for array instead of list.
  ;; I gave this only a 1% chance of success, but I figured I would try
  (loop with step = 0
        with results = (make-array (length nums) :element-type 'fixnum :initial-contents nums)
        for instruction in (reverse instructions)
        do (let ((compute (make-compute-opposite (subseq instruction 0 5))))
             (if (= 5 (length instruction))
                 (loop for i from 0 below (array-dimension results 0)
                       do (setf (aref results i) (funcall compute (aref results i))))
                 (setf results (satisfying compute (make-predicate (subseq instruction 5)) results))))
           (format t "~A length of results: ~A~%" (incf step) (length results))
        finally (return results)))

;; this works for the test set, but far too many possibilities for the real set
(defun part-2 ()
  (let* ((program (load-program "11a"))
         (forward-instructions (to-instructions program))
         (possible (reverse-instructions program (list 2026))))
    (length possible)))
