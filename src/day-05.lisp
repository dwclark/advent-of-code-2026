(defpackage :day-05
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-05)

(defun buttons ()
  (list "/3" "7" "*9" "0->1" "9" "*6" "bksp" "1->9" "oct"))

(defun to-function (s)
  (cond ((char= #\* (schar s 0))
         (let ((by (parse-integer s :start 1)))
           (lambda (display)
             (* display by))))
        
        ((char= #\/ (schar s 0))
         (let ((by (parse-integer s :start 1)))
           (lambda (display)
             (floor display by))))
        
        ((and (< 1 (length s)) (char= #\- (schar s 1)))
         (let ((old (schar s 0))
               (new (schar s 3)))
           (lambda (display)
             (parse-integer (substitute new old (format nil "~A" display))))))
         
         ((string= "oct" s)
          (lambda (display)
            (parse-integer (format nil "~O" display))))

        ((string= "bksp" s)
         (lambda (display)
           (cond ((= 0 display)
                  display)
                 ((< display 10)
                  0)
                 (t
                  (let ((tmp (format nil "~A" display)))
                    (parse-integer (subseq tmp 0 (1- (length tmp)))))))))

        ((= 1 (length s))
         (let ((to-add (parse-integer s)))
           (lambda (display)
             (+ (* 10 display) to-add))))))

(defun press-buttons (buttons results)
  (loop with intermediate = (make-hash-table)
        for button in buttons
        do (loop for num-display being the hash-keys in results
                 do (setf (gethash (funcall button num-display) intermediate) t))
        finally (loop for new-display being the hash-keys in intermediate
                      do (setf (gethash new-display results) new-display))))

(defun initialize ()
  (let ((buttons (mapcar #'to-function (buttons)))
        (results (make-hash-table)))
    (setf (gethash 0 results) t)
    (values buttons results)))

(defun part-1 ()
  (multiple-value-bind (buttons results) (initialize)
    (dotimes (count 3)
      (press-buttons buttons results))
    (reduce #'+ (alexandria:hash-table-keys results) :initial-value 0)))

(defun at-most-4 (func)
  (lambda (original)
    (let ((new-display (funcall func original)))
      (if (< new-display 10000)
          new-display
          original))))

(defun part-2 ()
  (multiple-value-bind (unwrapped results) (initialize)
    (loop with buttons = (mapcar #'at-most-4 unwrapped)
          with diff = 1
          while (/= 0 diff)
          do (let ((prev (hash-table-count results)))
               (press-buttons buttons results)
               (setf diff (- (hash-table-count results) prev)))
          finally (return (reduce #'+ (alexandria:hash-table-keys results) :initial-value 0)))))
