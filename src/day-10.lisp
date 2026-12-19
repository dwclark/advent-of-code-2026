(defpackage :day-10
  (:use :cl)
  (:import-from :utils #:read-day-file #:cons+)
  (:import-from :cl-heap #:fibonacci-heap #:add-to-heap #:pop-heap #:is-empty-heap-p #:decrease-key)
  (:import-from :split-sequence #:split-sequence)
  (:import-from :alexandria #:rcurry)
  (:export #:part-1 #:part-2))

(in-package :day-10)

(defparameter *deltas* '((1 . 0) (-1 . 0) (0 . 1) (0 . -1)))

(defun load-maze-info (day)
  (let ((list-mazes (split-sequence "" (read-day-file day) :test #'string=)))
    (flet ((parse-maze (the-list)
             (loop with maze = (make-hash-table :test 'equal)
                   with starts = nil
                   for row from 0 below (length the-list)
                   do (loop with line = (nth row the-list)
                            for col from 0 below (length line)
                            do (let ((c (char line col))
                                     (cell (cons row col)))
                                 (when (not (char= #\# c))
                                   (setf (gethash cell maze) c)
                                   (if (char= #\@ c)
                                       (push cell starts)))))
                   finally (return (list (reverse starts) maze)))))
      (mapcar #'parse-maze list-mazes))))

(defun single-solution (maze start answers)
  (let ((visited (make-hash-table :test #'equal))
        (queue (make-instance 'fibonacci-heap :key #'car)))
    (add-to-heap queue (list 0 start))
    (loop while (not (is-empty-heap-p queue))
          do (destructuring-bind (cost cell) (pop-heap queue)
               (setf (gethash cell visited) t)
               (if (char= #\S (gethash cell maze))
                   (progn
                     (setf (gethash start answers) cost)
                     (return-from single-solution cost)))
               (loop for delta in *deltas*
                     do (let ((next (cons+ delta cell)))
                          (if (and (gethash next maze)
                                   (not (gethash next visited)))
                              (add-to-heap queue (list (1+ cost) next))))))
          finally (return nil))))

(defun all-single-solutions (maze)
  (let ((answers (make-hash-table :test #'equal)))
    (loop for start being the hash-keys in maze
          do (single-solution maze start answers)
          finally (return answers))))

(defun full-info (maze-info)
  (mapcar #'(lambda (info)
              (list (first info) (second info) (all-single-solutions (second info))))
          maze-info))

(defun part-1 ()
  (let* ((maze-info (load-maze-info "10"))
         (full-info (full-info maze-info)))
    (reduce #'* (mapcar #'(lambda (full)
                            (destructuring-bind (starts maze answers) full
                              (loop for start in starts
                                    summing (gethash start answers))))
                        full-info))))

(defun grouped-solution (starts maze single-answers)
    (let ((visited (make-hash-table :test #'equal))
          (queue (make-instance 'fibonacci-heap :key #'car))
          (distance (rcurry #'gethash single-answers)))
      (labels ((heuristic-cost (cells)
                 (apply #'max (mapcar distance cells)))
               (at-goals (cells)
                 (every #'(lambda (cell)
                            (= 0 (gethash cell single-answers)))
                        cells))
               (next-cell (old delta)
                 (let ((new (cons+ old delta)))
                   (if (gethash new maze)
                       new
                       old))))
        
        (add-to-heap queue (cons (heuristic-cost starts) (cons 0 starts)))
        (loop while (not (is-empty-heap-p queue))
              do (destructuring-bind (h-cost cost &rest cells) (pop-heap queue)
                   (if (at-goals cells)
                       (return-from grouped-solution cost))
                   
                   (setf (gethash cells visited) t)
                   (loop for delta in *deltas*
                         do (let ((new (mapcar #'(lambda (cell) (next-cell cell delta)) cells)))
                              (if (not (gethash new visited))
                                  (add-to-heap queue (cons (+ 1 cost (heuristic-cost new)) (cons (1+ cost) new)))))))))))
                         
(defun part-2 ()
  (let* ((maze-info (load-maze-info "10"))
         (full-info (full-info maze-info)))
    (loop for (starts maze single-answers) in full-info
          do (let ((solution (grouped-solution starts maze single-answers)))
               (format t "~A~%" solution)))

    ))

    
                           
    

#|(defun load-mazes (day)
  (let ((the-list (read-day-file day)))
    (loop with the-list = (read-day-file day)
          with start = 0
          with end = 0
          while end
          collecting (progn
                       (setf end (position "" the-list :start start :test #'string=))
                       (if end
                           (prog1 (coerce (subseq the-list start end) 'vector)
                             (setf start (1+ end)))
                           (coerce (subseq the-list start) 'vector))))))

(defun find-starts (maze)
  (with-bounds (maze rows cols)
    (loop with ret = nil
          for row from 0 below rows
          do (loop for col from 0 below cols
                   do (if (char= #\@ (element maze row col))
                          (push (list row col) ret)))
          finally (return (reverse ret)))))

(defun next-neighbors-1 (maze row col visited)
  (loop with ret = nil
        for pair in (list (list (1+ row) col) (list (1- row) col) (list row (1+ col)) (list row (1- col)))
        do (if (and (not (char= #\# (element maze (first pair) (second pair))))
                    (not (gethash pair visited)))
               (push pair ret))
        finally (return ret)))

(defun maze-minimum-1 (maze start-cell)
  (let ((queue (make-instance 'fibonacci-heap :sort-fun #'< :key #'car))
        (visited (make-hash-table :test 'equal)))
    (add-to-heap queue (cons 0 start-cell))
    (loop while (not (is-empty-heap-p queue))
          do (let ((next (pop-heap queue)))
               (destructuring-bind (cost row col) next
                 (setf (gethash (cdr next) visited) (car next))
                 (if (char= #\S (element maze row col))
                     (return (values cost row col))
                     (loop for neighbor in (next-neighbors-1 maze row col visited)
                           do (add-to-heap queue (cons (1+ cost) neighbor))))))
          finally (return nil))))

(defun apply-to (maze the-list motion row/col)
  (loop for (row col) on the-list by #'cddr
        appending (let ((new-row (if (eq :row row/col) (funcall motion row) row))
                        (new-col (if (eq :col row/col) (funcall motion col) col)))
                    (if (char= #\# (element maze new-row new-col))
                        (list row col)
                        (list new-row new-col)))))

(defun next-neighbors-2 (maze the-list visited)
  (loop with ret = nil
        with functions = (list #'1+ #'1-)
        for row/col in '(:row :col)
        do (loop for func in functions
                 do (let ((new-list (apply-to maze the-list func row/col)))
                      (if (not (gethash new-list visited))
                          (push new-list ret))))
        finally (return ret)))

(defun maze-minimum-2 (maze start-at goals)
  (let ((queue (make-instance 'fibonacci-heap :sort-fun #'< :key #'(lambda (stored &optional new-val)
                                                                     (if new-val
                                                                         (setf (car stored) new-val)
                                                                         (car stored)))))
        (visited (make-hash-table :test 'equal))
        (scheduled (make-hash-table :test 'equal)))
    
    (labels ((add-heap (coordinates cost)
               (let ((previous (gethash coordinates scheduled)))
                 (if previous
                     (destructuring-bind (node prev-cost) previous
                       (if (< cost prev-cost)
                           (progn
                             (decrease-key queue node cost)
                             (setf (gethash coordinates scheduled) (list node cost)))))
                     (multiple-value-bind (item node) (add-to-heap queue (cons cost coordinates))
                       (setf (gethash coordinates scheduled) (list node cost))))))
             
             (at-goal-p (coordinates)
               (loop with at-goal = t
                     for (row col) on coordinates by #'cddr
                     do (if (not (char= #\S (element maze row col)))
                            (setf at-goal nil))
                     finally (return at-goal))))
      
      (add-heap start-at 0)
      (loop while (not (is-empty-heap-p queue))
            do (let ((next (pop-heap queue)))
                 (destructuring-bind (cost &rest coordinates) next
                   (setf (gethash coordinates visited) t)
                   (remhash coordinates scheduled)
                   (if (at-goal-p coordinates)
                       (return cost)
                       (loop for neighbor in (next-neighbors-2 maze coordinates visited)
                             do (add-heap neighbor (1+ cost))))))
            finally (return nil)))))

(defun part-1 ()
  (loop for maze in (load-mazes "10")
        collecting (loop for start-cell in (find-starts maze)
                         summing (maze-minimum-1 maze start-cell)) into costs
        finally (return (reduce #'* costs :initial-value 1))))
                         

(defun part-2 ()
  (let* ((maze (second (load-mazes "10")))
         (starts (flatten (find-starts maze)))
         (goals (loop for start-cell in (find-starts maze)
                      appending (multiple-value-bind (cost row col) (maze-minimum-1 maze start-cell)
                                  (list row col)))))
    (maze-minimum-2 maze starts goals)))
|#
