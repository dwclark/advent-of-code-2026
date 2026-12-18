(defpackage :day-09
  (:use :cl)
  (:import-from :utils #:read-day-file)
  (:export #:part-1 #:part-2))

(in-package :day-09)

(defmacro with-neighbors ((grid row col) &body spec)
  `(let ((self (element grid row col))
         (left (element grid row (1- col)))
         (right (element grid row (1+ col)))
         (above (element grid (1- row) col))
         (below (element grid (1+ row) col)))
     ,@spec))

(defmacro with-bounds ((grid rows cols) &body spec)
  `(let ((,rows (array-dimension ,grid 0))
         (,cols (array-dimension (aref ,grid 0) 0)))
     ,@spec))

(defun load-grid (day)
  (coerce (read-day-file day) 'vector))

(defun (setf element) (new-value grid row col)
  (with-bounds (grid rows cols)
    (if (and (< -1 row rows) (< -1 col cols))
        (progn
          (setf (aref (aref grid row) col) new-value)
          new-value)
        (error "~A ~A is not in bounds for setf" row col))))

(defun element (grid row col)
  (with-bounds (grid rows cols)
      (if (and (< -1 row rows) (< -1 col cols))
          (aref (aref grid row) col)
          #\#)))

(defun c-member (c the-set)
  (member c the-set :test #'char=))

(defun free-directions (grid row col)
  (with-neighbors (grid row col)
    (let ((ret nil))
      (if (c-member above '(#\. #\| #\F #\7))
          (push :above ret))
      
      (if (c-member below '(#\. #\| #\L #\J))
          (push :below ret))
      
      (if (c-member left '(#\. #\- #\F #\L))
          (push :left ret))
      
      (if (c-member right '(#\. #\- #\7 #\J))
          (push :right ret))
      
      (reverse ret))))

(defun free-replacement (grid row col)
  (let ((free-dirs (free-directions grid row col)))
    (if (= 2 (length free-dirs))
        (progn
          (cond ((equal '(:above :below) free-dirs)
                 #\|)
                ((equal '(:left :right) free-dirs)
                 #\-)
                ((equal '(:below :right) free-dirs)
                 #\F)
                ((equal '(:below :left) free-dirs)
                 #\7)
                ((equal '(:above :right) free-dirs)
                 #\L)
                ((equal '(:above :left) free-dirs)
                 #\J)
                (t (error "bad combo of directions"))))
        nil)))

(defparameter *above-connection* '(#\| #\F #\7))
(defparameter *possible-above* (cons #\. *above-connection*))
(defparameter *below-connection* '(#\| #\L #\J))
(defparameter *possible-below* (cons #\. '(#\| #\L #\J)))
(defparameter *right-connection* '(#\- #\7 #\J))
(defparameter *possible-right* (cons #\. '(#\- #\7 #\J)))
(defparameter *left-connection* '(#\- #\F #\L))
(defparameter *possible-left* (cons #\. '(#\- #\F #\L)))

(defun constrained-replacement (grid row col)
  (with-neighbors (grid row col)
    (cond ((and (c-member left *left-connection*) 
                (c-member right *right-connection*))
           #\-)
          
          ((and (c-member above *above-connection*)
                (c-member below *below-connection*))
           #\|)
          
          ((and (c-member right *right-connection*)
                (c-member below *below-connection*))
           #\F)
          
          ((and (c-member right *right-connection*)
                (c-member above *above-connection*))
           #\L)
          
          ((and (c-member above *above-connection*)
                (c-member left *left-connection*))
           #\J)
          
          ((and (c-member left *left-connection*)
                (c-member below *below-connection*))
           #\7)
          
          (t nil))))

(defun next-traverse (grid from-row from-col row col)
  (let ((current (element grid row col)))
    (cond ((char= current #\|)
           (if (< from-row row)
               (values (1+ row) col)
               (values (1- row) col)))

          ((char= current #\-)
           (if (< from-col col)
               (values row (1+ col))
               (values row (1- col))))

          ((char= current #\F)
           (if (< col from-col)
               (values (1+ row) col)
               (values row (1+ col))))

          ((char= current #\7)
           (if (< from-col col)
               (values (1+ row) col)
               (values row (1- col))))

           ((char= current #\L)
            (if (< from-row row)
                (values row (1+ col))
                (values (1- row) col)))

           ((char= current #\J)
            (if (< from-row row)
                (values row (1- col))
                (values (1- row) col)))

           (t (error "unanticipated movement")))))
               
(defun traverse (grid anchor-row anchor-col start-row start-col)
  (if (or (not anchor-row) (not anchor-col))
      (return-from traverse (values -1 -1 nil)))
  
  (let ((travelled (make-hash-table :test 'equal))
        (prev-row anchor-row)
        (prev-col anchor-col)
        (current-row start-row)
        (current-col start-col))
    (setf (gethash (cons anchor-row anchor-col) travelled) t)
    (loop while (and (not (gethash (cons current-row current-col) travelled))
                     (not (char= #\. (element grid current-row current-col))))
          do (setf (gethash (cons current-row current-col) travelled) t)
             (psetf prev-row current-row
                    prev-col current-col
                    (values current-row current-col) (next-traverse grid prev-row prev-col current-row current-col))
          finally (return (if (char= #\. (element grid current-row current-col))
                              (values prev-row prev-col travelled)
                              (values current-row current-col (hash-table-count travelled)))))))

(defun possible-at (grid row col)
  (with-neighbors (grid row col)
    (let ((ret nil))
      (if (and (c-member left *possible-left*)
               (c-member right *possible-right*)
               (not (c-member above *above-connection*))
               (not (c-member below *below-connection*)))
          (push #\- ret))
      
      (if (and (c-member above *possible-above*)
               (c-member below *possible-below*)
               (not (c-member left *left-connection*))
               (not (c-member right *right-connection*)))
          (push #\| ret))

      (if (and (c-member below *possible-below*)
               (c-member right *possible-right*)
               (not (c-member left *left-connection*))
               (not (c-member above *above-connection*)))
          (push #\F ret))

      (if (and (c-member below *possible-below*)
               (c-member left *possible-left*)
               (not (c-member above *above-connection*))
               (not (c-member right *right-connection*)))
          (push #\7 ret))

      (if (and (c-member above *possible-above*)
               (c-member right *possible-right*)
               (not (c-member below *below-connection*))
               (not (c-member left *left-connection*)))
          (push #\L ret))

      (if (and (c-member above *possible-above*)
               (c-member left *possible-left*)
               (not (c-member below *below-connection*))
               (not (c-member right *right-connection*)))
          (push #\J ret))

      ret)))

(defun finished-p (grid)
  (with-bounds (grid rows cols)
    (loop for row from 0 below rows
          do (loop for col from 0 below cols
                   do (if (char= #\. (element grid row col))
                          (return-from finished-p nil)))
          finally (return t))))

(defun clone (grid)
  (loop with ret = (make-array (length grid) :element-type 'string)
        for row from 0 below (length grid)
        do (setf (aref ret row) (copy-seq (aref grid row)))
        finally (return ret)))
                          
(defun partial-pass (grid func)
  (with-bounds (grid rows cols)
    (loop with changed = nil
          for row from 0 below rows
          do (loop for col from 0 below cols
                   do (if (char= #\. (element grid row col))
                          (let ((rw (funcall func grid row col)))
                            (when rw
                              (setf (element grid row col) rw)
                              (setf changed t)))))
          finally (return (values changed grid)))))
  
(defun partial-fix-grid (grid)
  (loop with changed = t
        while changed
        do (multiple-value-bind (c1 grid1) (partial-pass grid #'free-replacement)
             (multiple-value-bind (c2 grid2) (partial-pass grid1 #'constrained-replacement)
               (setf grid grid2)
               (setf changed (or c1 c2))))
        finally (return grid)))

(defun find-nearest-connection (grid row col)
  (with-neighbors (grid row col)
    (cond ((c-member left *left-connection*)
           (values row (1- col)))

          ((c-member above *above-connection*)
           (values (1- row) col))

          ((c-member right *right-connection*)
           (values row (1+ col)))

          ((c-member below *below-connection*)
           (values (1+ row) col))

          (t (values nil nil)))))

(defun find-next-empty (grid current-row current-col)
  (with-bounds (grid rows cols)
    (loop for col from (1+ current-col) below cols
          do (if (char= #\. (element grid current-row col))
                 (return-from find-next-empty (values current-row col))))
    (loop for row from (1+ current-row) below rows
          do (loop for col from 0 below cols
                   do (if (char= #\. (element grid row col))
                          (return-from find-next-empty (values row col))))
          finally (return (values nil nil)))))

(defun final-fix-grid (grid row col)
  (multiple-value-bind (next-row next-col) (find-next-empty grid row col)
    (if next-row
        (let ((possible (possible-at grid next-row next-col)))
          (if (not possible)
              (return-from final-fix-grid nil) ;; nothing possible, back out
              (loop for new-value in possible
                    do (let ((copy (clone grid)))
                         (setf (element copy next-row next-col) new-value)
                         (multiple-value-bind (prev-row prev-col) (find-nearest-connection grid next-row next-col)
                           (multiple-value-bind (t-row t-col table) (traverse copy prev-row prev-col next-row next-col)
                             (let ((cycle? (and (eql t-row prev-row) (eql t-col prev-col))))
                               (cond ((and cycle? (finished-p copy))
                                      (return-from final-fix-grid copy))
                                     ((not cycle?)
                                      (let ((solution (final-fix-grid copy next-row next-col)))
                                        (if solution
                                            (return-from final-fix-grid solution)))))))))
                    finally (return nil))))
        grid)))

(defun base-print-time (c)
  (case c
    (#\| 2)
    (#\- 3)
    (#\F 5)
    (#\7 7)
    (#\L 11)
    (#\J 13)
    (otherwise 0)))

(defun actual-print-time (grid row col)
  (* (base-print-time (element grid row col)) (+ 1 row (* 1000 col))))

(defun grid-print-time (grid)
  (loop with rows = (length grid)
        with cols = (length (aref grid 0))
        for row from 0 below rows
        summing (loop for col from 0 below cols
                      summing (actual-print-time grid row col))))

(defun print-result (grid)
  (loop for line across grid
        do (format t "~A~%" line)))

(defun part-1 ()
  (let ((grid (load-grid "09")))
    (grid-print-time (partial-fix-grid grid))))

(defun part-2 ()
  (let ((grid (partial-fix-grid (load-grid "09"))))
    (grid-print-time (final-fix-grid grid 0 0))))
