(defpackage :day-07
  (:use :cl :utils :linear-programming)
  (:export #:part-1 #:part-2))

(in-package :day-07)

(defparameter *cache* nil)

(defun to-symbols (s)
  (remove nil (loop with sym = :null
                    with pos = 0
                    with read-from = (substitute #\Space #\, s)
                    while sym
                    collecting (progn
                                 (setf (values sym pos) (read-from-string read-from nil nil :start pos))
                                 sym))))

(defun unknown-symbols (syms)
  (let ((ret nil))
    (labels ((push-if-missing (sym)
               (if (not (gethash sym *cache*))
                   (push sym ret))))
      (cond ((and (eq 'is (second syms)) (eq 'at (third syms)))
             (push-if-missing (first syms)))

            ((and (eq 'is (second syms)) (eq 'from (fifth syms)))
             (push-if-missing (first syms))
             (push-if-missing (sixth syms)))

            ((and (eq 'is (second syms)) (eq 'between (third syms)))
             (push-if-missing (first syms))
             (push-if-missing (fourth syms))
             (push-if-missing (sixth syms)))

            (t (error "bad case in unknown-symbols"))))
    ret))

(defun solve-at (unknown syms)
  (setf (gethash unknown *cache*) (cons (fourth syms) (fifth syms))))

(defun solve-from (unknown syms)
  (if (eq unknown (first syms))
      (setf (gethash unknown *cache*)
            (cons+ (cons (third syms) (fourth syms))
                   (gethash (sixth syms) *cache*)))
      (setf (gethash unknown *cache*)
            (cons+ (cons (- (third syms)) (- (fourth syms)))
                   (gethash (first syms) *cache*)))))

(defun solve-between (unknown syms)
  (cond ((eq unknown (first syms))
         (setf (gethash unknown *cache*)
               (cons-mid (gethash (fourth syms) *cache*)
                         (gethash (sixth syms) *cache*))))

        ((eq unknown (fourth syms))
         (setf (gethash unknown *cache*)
               (let ((mid (gethash (first syms) *cache*))
                     (other (gethash (sixth syms) *cache*)))
                 (cons (- (* 2 (car mid)) (car other))
                       (- (* 2 (cdr mid)) (cdr other))))))

        ((eq unknown (sixth syms))
         (setf (gethash unknown *cache*)
               (let ((mid (gethash (first syms) *cache*))
                     (other (gethash (fourth syms) *cache*)))
                 (cons (- (* 2 (car mid)) (car other))
                       (- (* 2 (cdr mid)) (cdr other))))))
        
        (t (error "bad in solve-betwen"))))

(defun solve (unknown syms)
  (cond ((and (eq 'is (second syms)) (eq 'at (third syms)))
         (solve-at unknown syms))
        
        ((and (eq 'is (second syms)) (eq 'from (fifth syms)))
         (solve-from unknown syms))
        
        ((and (eq 'is (second syms)) (eq 'between (third syms)))
         (solve-between unknown syms))
        
        (t (error "bad case in solve"))))

;; NOT all solvable with this type of directed graph
;; Lots of leftovers, one of which is X.
;; There are other, more complicated constraints, that can be used
;; Strategy: Figure out which letters X depends on and are NOT
;; already in the cache. Focus on those. Maybe there are not that many?
;; Maybe there are rules that can find them with a bit of complex programming?
;; The other hint seems to be to use a solver package to solve
;; the system of equations.
(defun solve-all (day)
  (let* ((sym-lines (mapcar #'to-symbols (read-day-file day))))
    (loop with leftover = sym-lines
          while leftover
          do (loop with unsolved = nil
                   for syms in leftover
                   do (let ((unknowns (unknown-symbols syms)))
                        (if (= 1 (length unknowns))
                            (solve (first unknowns) syms)
                            (push syms unsolved)))
                   finally (if (/= (length unsolved) (length leftover))
                               (setf leftover unsolved)
                               (return-from solve-all unsolved))))))

(defun find-it (sym)
  (let ((*cache* (make-hash-table :test 'eq)))
    (solve-all "07")
    (gethash sym *cache*)))

(defun part-1 ()
  (let ((solution (find-it 'shovel)))
    (format nil "~A,~A" (car solution) (cdr solution))))

(defun x-sym (sym)
  (intern (concatenate 'string (string sym) "X")))

(defun y-sym (sym)
  (intern (concatenate 'string (string sym) "Y")))

(defun at-constraint (syms)
  ;;(GNMJ IS AT 15593 14562)
  (let ((x (x-sym (first syms)))
        (y (y-sym (first syms))))
    `((= ,x ,(fourth syms))
      (= ,y ,(fifth syms)))))

(defun from-constraint (syms)
  ;;(JF IS -62 -119 FROM RHMG)
  (let ((rhsx (x-sym (sixth syms)))
        (rhsy (y-sym (sixth syms)))
        (lhsx (x-sym (first syms)))
        (lhsy (y-sym (first syms))))
    `((= (+ ,rhsx ,(third syms)) ,lhsx)
      (= (+ ,rhsy ,(fourth syms)) ,lhsy))))

(defun between-constraint (syms)
  ;;(MGS IS BETWEEN SGQCS AND SN)
  (let ((x1 (x-sym (fourth syms)))
        (x2 (x-sym (sixth syms)))
        (y1 (y-sym (fourth syms)))
        (y2 (y-sym (sixth syms)))
        (midx (x-sym (first syms)))
        (midy (y-sym (first syms))))
    `((= (/ (+ ,x1 ,x2) 2) ,midx)
      (= (/ (+ ,y1 ,y2) 2) ,midy))))

(defun solve-system (lines sym)
  (let* ((constraints (loop with all = nil
                            for line in lines
                            do (cond ((find 'at line)
                                      (setf all (append (at-constraint line) all)))
                                     ((find 'from line)
                                      (setf all (append (from-constraint line) all)))
                                     ((find 'between line)
                                      (setf all (append (between-constraint line) all))))
                            finally (return all)))
         (objective `(max (= nothing (+ ,(x-sym sym) ,(y-sym sym))))))

    (let* ((problem (parse-linear-problem objective constraints))
           (solution (solve-problem problem)))
      (cons (solution-variable solution (x-sym sym))
            (solution-variable solution (y-sym sym))))))
        
(defun part-2 ()
  ;; can solve part-1 in the exact same way, just solving for 'shovel instead of 'x
  (let* ((lines (mapcar #'to-symbols (read-day-file "07")))
         (solution (solve-system lines 'x)))
    (format nil "~A,~A" (car solution) (cdr solution))))
