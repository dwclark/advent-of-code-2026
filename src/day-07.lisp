(defpackage :day-07
  (:use :cl :utils)
  (:export #:part-1 #:part-2))

(in-package :day-07)

(defun to-symbols (s)
  (remove nil (loop with sym = :null
                    with pos = 0
                    with read-from = (substitute #\Space #\, s)
                    while sym
                    collecting (progn
                                 (setf (values sym pos) (read-from-string read-from nil nil :start pos))
                                 sym))))

(defun load-ops (day)
  (let* ((lines (read-day-file day))
         (table (make-hash-table :test #'eq)))
    
    (loop for line in lines
          do (let ((syms (to-symbols line)))
               (cond ((and (eq 'is (second syms)) (eq 'at (third syms)))
                      (setf (gethash (first syms) table)
                            (lambda ()
                              (cons (fourth syms) (fifth syms)))))
                     
                     ((and (eq 'is (second syms)) (eq 'from (fifth syms)))
                      (setf (gethash (first syms) table)
                            (lambda ()
                              (cons+ (cons (third syms) (fourth syms))
                                     (funcall (gethash (sixth syms) table))))))
                     
                     ((and (eq 'is (second syms)) (eq 'between (third syms)))
                      (setf (gethash (first syms) table)
                            (lambda ()
                              (cons-mid (funcall (gethash (fourth syms) table))
                                        (funcall (gethash (sixth syms) table))))))
                      
                      (t (error "bad case")))))
    table))

(defun find-location (sym day)
  (let* ((table (load-ops day))
         (coords (funcall (gethash sym table))))
    (format nil "~A,~A" (car coords) (cdr coords))))

(defun part-1 ()
  (find-location 'shovel "07"))

(defun part-2 ()

  0)
