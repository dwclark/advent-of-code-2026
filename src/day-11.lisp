(defpackage :day-11
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:import-from :alexandria #:flatten #:rcurry #:curry)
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

(defun make-range (v1 v2) (cons (min v1 v2) (max v1 v2)))
(defun range-lower (r) (car r))
(defun range-upper (r) (cdr r))
(defun range-size (r) (1+ (- (range-upper r) (range-lower r))))
(defun range-sorter (r1 r2) (< (range-lower r1) (range-lower r2)))

(defun range-overlap-p (r1 r2)
  (<= (range-lower r2) (1+ (range-upper r1))))

(defun range-coalesce (r1 r2)
  (make-range (min (range-lower r1) (range-lower r2))
              (max (range-upper r1) (range-upper r2))))

(defun range-keep< (r val)
  (cond ((< (range-upper r) val)
         r)

        ((<= val (range-lower r))
         nil)

        (t (make-range (range-lower r) (1- val)))))

(defun range-keep<= (r val)
  (cond ((<= (range-upper r) val)
         r)

        ((< val (range-lower r))
         nil)

        (t (make-range (range-lower r) val))))

(defun range-keep> (r val)
  (cond ((> (range-lower r) val)
         r)

        ((>= val (range-upper r))
         nil)

        (t (make-range (1+ val) (range-upper r)))))

(defun range-keep>= (r val)
  (cond ((>= (range-lower r) val)
         r)

        ((< (range-upper r) val)
         nil)

        (t (make-range val (range-upper r)))))

(defun sort-and-coalesce (vec)
  (if (= 1 (length vec))
      (return-from sort-and-coalesce vec))
  
  (sort vec #'range-sorter)
  (labels ((coalesce-possible (current vec index)
             (loop for i from index below (length vec)
                   do (if (range-overlap-p current (aref vec i))
                          (setf current (range-coalesce current (aref vec i)))
                          (return (values current i)))
                   finally (return (values current (length vec))))))
    (loop with new-vec = (make-array 0 :adjustable t :fill-pointer 0)
          with index = 0
          while (< index (length vec))
          do (multiple-value-bind (coalesced next-index) (coalesce-possible (aref vec index) vec index)
               (vector-push-extend coalesced new-vec)
               (setf index next-index))
             
          finally (return new-vec))))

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

(defun not-matching (vec op number)
  (let ((filter (if (eq '< op) #'range-keep>= #'range-keep<=)))
    (remove-if #'null (map 'vector (rcurry filter number) vec))))

(defun compute-range (compute r)
  (let* ((lower (range-lower r))
         (upper (range-upper r))
         (new-lower (funcall compute lower))
         (new-upper (funcall compute upper)))
    (make-range new-lower new-upper)))

(defun compute-matching (compute vec op number)
  (let* ((filter (rcurry (if (eq '< op) #'range-keep< #'range-keep>) number))
         (transform (curry #'compute-range compute))
         (transformed (map 'vector transform vec))
         (filtered (map 'vector filter transformed)))
    (remove-if #'null filtered)))

(defun inverse-instructions (instructions target)
  (let ((results (make-array 0 :adjustable t :fill-pointer 0)))
    (labels ((add-back (one two)
               (setf (fill-pointer results) 0)
               (loop for item across one
                     do (vector-push-extend item results))
               (loop for item across two
                     do (vector-push-extend item results))))

      (vector-push-extend (make-range target target) results)
      (loop with step = 0
            for instruction in (reverse instructions)
            do (let ((compute (make-compute-opposite (subseq instruction 0 5))))
                 (if (= 5 (length instruction))
                     (loop for i from 0 below (length results)
                           do (let ((r (aref results i)))
                                (setf (aref results i) (compute-range compute r))))
                     (destructuring-bind (ifexp acc op number) (subseq instruction 5)
                       (add-back (not-matching results op number)
                                 (compute-matching compute results op number))))

                 (format t "~A ~A~%" (incf step) instruction)
                 ;(format t "~A~%" results)
                 (setf results (sort-and-coalesce results))
                                        ;(format t "~A~%" results))))
                 )))
    results))

;; this works for the test set, but far too many possibilities for the real set
(defun part-2 ()
  (let* ((program (load-program "11"))
         (forward-instructions (to-instructions program))
         (possible (inverse-instructions program 2026)))
    (reduce #'+ possible :key #'range-size :initial-value 0)))
