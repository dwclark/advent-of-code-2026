(defpackage :day-06
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-06)

(declaim (optimize (safety 3) (speed 0) (debug 3)))

(defstruct (point (:conc-name nil))
  (id -1 :type fixnum)
  (connections nil :type list)
  (coordinates nil :type (or null cons))
  (north nil :type (or null fixnum))
  (east nil :type (or null fixnum))
  (south nil :type (or null fixnum))
  (west nil :type (or null fixnum)))

(defun initial-point (id connections)
  (make-point :id id :connections connections))

(defun made-connections (point)
  (remove nil (list (north point) (south point) (west point) (east point))))

(defun missing-connections (point)
  (set-difference (connections point) (made-connections point)))

(defun point-on-side (point side connections)
  (let ((point-id (slot-value point side)))
    (if point-id
        (gethash point-id connections)
        nil)))

(defun parse-line (line)
  (read-from-string (concatenate 'string "(" (substitute #\Space #\, (substitute #\Space #\- line)) ")")))

(defun load-connections ()
  (let ((simple (read-day-file "06")))
    (loop with all = (make-hash-table)
          for the-list in (mapcar #'parse-line simple)
          do (let* ((anchor-id (car the-list))
                    (others (cdr the-list))
                    (tmp (gethash anchor-id all)))

               (if tmp
                   (setf (connections tmp) (append (connections tmp) others))
                   (setf (gethash anchor-id all) (make-point :id anchor-id :connections others)))
               
               (loop for other in others
                     do (let ((tmp (gethash other all)))
                          (if tmp
                              (setf (connections tmp) (append (connections tmp) (list anchor-id)))
                              (setf (gethash other all) (make-point :id other :connections (list anchor-id)))))))
          finally (return all))))

(defun find-corners (connections)
  (loop for id being the hash-keys in connections using (hash-value point)
        collecting (if (= 2 (length (connections point))) point nil) into possible
        finally (return (remove nil possible))))

(defun load-everything (&optional (pick-corner #'car) (pick-n #'car) (pick-e #'cadr))
    (let* ((connections (load-connections))
           (sw-corner (funcall pick-corner (find-corners connections)))
           (n-corner (gethash (funcall pick-n (connections sw-corner)) connections))
           (e-corner (gethash (funcall pick-e (connections sw-corner)) connections)))
      (setf (coordinates sw-corner) (cons 0 0)
            (coordinates n-corner) (cons 0 1)
            (coordinates e-corner) (cons 1 0)
            (north sw-corner) (id n-corner)
            (south n-corner) (id sw-corner)
            (east sw-corner) (id e-corner)
            (west e-corner) (id sw-corner))
      
      (loop named anchor-loop
            with anchor = sw-corner
            while anchor
            do (loop with current = anchor
                     while current
                     do (let ((nw (point-on-side current 'north connections))
                              (se (point-on-side current 'east connections)))
                          (if (not nw)
                              (let ((found (car (missing-connections current))))
                                (when found
                                  (setf nw (gethash found connections))
                                  (setf (coordinates nw) (cons (car (coordinates current)) (1+ (cdr (coordinates current)))))
                                  (setf (north current) (id nw))
                                  (setf (south nw) (id current)))))
                          
                          (if (not se)
                              (let ((found (car (missing-connections current))))
                                (when found
                                  (setf se (gethash found connections))
                                  (setf (coordinates se) (cons (1+ (car (coordinates current))) (cdr (coordinates current))))
                                  (setf (east current) found)
                                  (setf (west se) (id current)))))
                          
                          (when (and se nw)
                            (let* ((ne-id (car (intersection (missing-connections nw) (missing-connections se))))
                                   (ne (gethash ne-id connections)))
                              (setf (coordinates ne) (cons (1+ (car (coordinates current))) (1+ (cdr (coordinates current)))))
                              (setf (east nw) ne-id)
                              (setf (west ne) (id nw))
                              (setf (north se) ne-id)
                              (setf (south ne) (id se))))
                          
                          (setf current se))
                     finally (when (not (north anchor))
                               (let ((found (car (missing-connections anchor))))
                                 (when found
                                   (let ((n (gethash found connections)))
                                     (setf (coordinates n) (cons (car (coordinates anchor)) (1+ (cdr (coordinates anchor)))))
                                     (setf (north anchor) found)
                                     (setf (south n) (id anchor))))))
                             (setf anchor (point-on-side anchor 'north connections))))
      (values sw-corner connections)))


(defun part-1 ()
  (multiple-value-bind (sw-corner connections) (load-everything)
    (let* ((side-length (loop with current = sw-corner
                              while current
                              summing 1 into total
                              do (setf current (point-on-side current 'east connections))
                              finally (return total)))
           (hops (floor side-length 2))
           (pt sw-corner))
      (dotimes (count hops)
        (setf pt (point-on-side pt 'east connections))
        (setf pt (point-on-side pt 'north connections)))
      
      (id pt))))

(defun part-2 ()
  (labels ((coord- (c1 c2)
             (cons (- (car c1) (car c2)) (- (cdr c1) (cdr c2))))
           (coord+ (c1 c2)
             (cons (+ (car c1) (car c2)) (+ (cdr c1) (cdr c2)))))
    (let ((d1->2 (coord- (cons 47 30) (cons 29 59)))
          (d1->3 (coord- (cons 47 30) (cons 56 35)))
          (d2->3 (coord- (cons 29 59) (cons 56 35))))

      (loop for pick-corner in (list #'car #'cadr #'caddr #'cadddr)
            do (loop with pickers = (list #'car #'cadr)
                     for pick-n in pickers
                     do (let ((pick-e (car (set-difference pickers (list pick-n)))))
                          (multiple-value-bind (sw-corner connections) (load-everything pick-corner pick-n pick-e)
                            (let ((one (gethash 1 connections))
                                  (two (gethash 2 connections))
                                  (three (gethash 3 connections)))
                              (if (and (equal d1->2 (coord- (coordinates one) (coordinates two)))
                                       (equal d1->3 (coord- (coordinates one) (coordinates three)))
                                       (equal d2->3 (coord- (coordinates two) (coordinates three))))
                                  (let* ((shift (coord- (cons 47 30) (coordinates one)))
                                         (correct (coord+ shift (coordinates (gethash 2026 connections)))))
                                    (return-from part-2 (format nil "~A,~A" (car correct) (cdr correct)))))))))))))
