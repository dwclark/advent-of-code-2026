(defpackage :utils
  (:use :cl)
  (:export #:read-file #:read-day-file #:split-blank-lines #:read-blank-line-blocks #:day-file-path
           #:read-lists-of-symbols #:print-assert
           #:bit-vector->integer #:integer->bit-vector #:power-set #:range-overlap-p
           #:cons+ #:cons- #:cons-mid
           #:*to-add/8* #:hashes->alists #:execute-all))

(in-package :utils)

(defun day-file-path (day)
  (asdf:system-relative-pathname "advent-of-code-2026" (concatenate 'string "inputs/day-" day)))

(defun read-file (file-name)
  (with-open-file (stm file-name)
    (loop for line = (read-line stm nil)
          while line
          collect line)))

(defun read-2d-world (day)
  (let ((init (mapcar #'(lambda (s) (map 'list #'digit-char-p s)) (read-day-file day))))
    (make-array (list (length init) (length (car init)))
                :initial-contents init)))

(defparameter *to-add/8* '((-1 . -1) (-1 . 0)  (-1 . 1)
                           (0 . -1)            (0 . 1)
                           (1 . -1)  (1 . 0)   (1 . 1)))

(defparameter *to-add/4* '(          (-1 . 0)
                           (0 . -1)            (0 . 1)
                                     (1 . 0)))

(defparameter *to-add/2* '((0 . 1) (1 . 0)))

(defun each-neighbor/8 (world row col func)
  (let ((max-row (array-dimension world 0))
        (max-col (array-dimension world 1)))
    (flet ((legal-p (r c)
             (and (<= 0 r) (<= 0 c)
                  (< r max-row) (< c max-col))))

      (loop for (add-row . add-col) in *to-add/8*
            do (let ((new-row (+ add-row row))
                     (new-col (+ add-col col)))
                 (if (legal-p new-row new-col)
                     (funcall func new-row new-col)))))))

(defun each-neighbor/4 (world row col func)
  (let ((max-row (array-dimension world 0))
        (max-col (array-dimension world 1)))
    (flet ((legal-p (r c)
             (and (<= 0 r) (<= 0 c)
                  (< r max-row) (< c max-col))))

      (loop for (add-row . add-col) in *to-add/4*
            do (let ((new-row (+ add-row row))
                     (new-col (+ add-col col)))
                 (if (legal-p new-row new-col)
                     (funcall func new-row new-col)))))))

(defun each-neighbor/2 (world row col func)
  (let ((max-row (array-dimension world 0))
        (max-col (array-dimension world 1)))
    (flet ((legal-p (r c)
             (and (<= 0 r) (<= 0 c)
                  (< r max-row) (< c max-col))))

      (loop for (add-row . add-col) in *to-add/2*
            do (let ((new-row (+ add-row row))
                     (new-col (+ add-col col)))
                 (if (legal-p new-row new-col)
                     (funcall func new-row new-col)))))))

(defun read-day-file (day)
  (read-file (day-file-path day)))

(defun read-lists-of-symbols (day)
  (mapcar #'(lambda (line)
              (read-from-string (concatenate 'string "(" line ")")))
          (read-day-file day)))

(defun read-blank-line-blocks (day)
  (let ((blocks nil)
        (current ""))
    (with-open-file (stm (day-file-name day))
      (loop for line = (read-line stm nil)
            while line
            do (if (< 0 (length line))
                   (progn (if (= 0 (length current))
                              (setf current line)
                              (setf current (concatenate 'string current (vector #\Newline) line))))
                   (progn
                     (push current blocks)
                     (setf current "")))
            finally (return (progn
                              (push current blocks)
                              (nreverse blocks)))))))

(defun load-numbers (day)
  (map 'vector #'parse-integer (read-day-file day)))

(defun power-set (arg-list)
  (if (null arg-list)
      (list nil)
      (let ((prev (power-set (rest arg-list))))
        (append (mapcar (lambda (e)
                          (append (list (first arg-list)) e))
                        prev)
                prev))))
                        
(defun split-blank-lines (lines)
  (let ((list-of-lists nil)
        (current nil))
    (loop for line in lines
          do (if (= 0 (length line))
                 (progn
                   (push (nreverse current) list-of-lists)
                   (setf current nil))
                 (push line current))
          finally (return (progn
                            (push (nreverse current) list-of-lists)
                            (nreverse list-of-lists))))))

(defun bit-vector->integer (bit-vector)
  (reduce #'(lambda (first-bit second-bit)
              (+ (* first-bit 2) second-bit))
          bit-vector))

(defun integer->bit-vector (width arg)
  (loop for i from (1- width) downto 0
        with bitvec = (make-array width :element-type 'bit)
        with num = arg
        do (progn
             (setf (aref bitvec i) (rem num 2))
             (setf num (floor (/ num 2))))
        finally (return bitvec)))

(defun range-overlap-p (one two)
  (or (<= (car one) (car two) (cdr one))
      (<= (car one) (cdr two) (cdr one))))

(defun cons- (c1 c2)
  (cons (- (car c1) (car c2)) (- (cdr c1) (cdr c2))))

(defun cons+ (c1 c2)
  (cons (+ (car c1) (car c2)) (+ (cdr c1) (cdr c2))))

(defun cons-mid (c1 c2)
  (cons (/ (+ (car c1) (car c2)) 2) (/ (+ (cdr c1) (cdr c2)) 2)))

(defun print-assert (package part should-be)
  (let ((result (funcall (find-symbol part package))))
    (assert (equal result should-be))
    (format t "~A ~A: ~A~%" package part result)))

(defun hashes->alists (table)
  (loop for k being the hash-keys of table using (hash-value v)
        collect (cons k (if (hash-table-p v)
                            (hashes->alists v)
                            v))))
(defun execute-all ()
  (let ((all '((:day-01 "PART-1" 273992372)
               (:day-01 "PART-2" 100606968)
               (:day-02 "PART-1" 3690)
               (:day-02 "PART-2" 6115)
               (:day-03 "PART-1" 275)
               (:day-03 "PART-2" 906)
               (:day-04 "PART-1" 7835)
               (:day-04 "PART-2" 1832)
               (:day-05 "PART-1" 23444)
               (:day-05 "PART-2" 40914088)
               (:day-06 "PART-1" 1327)
               (:day-06 "PART-2" "33,54")
               (:day-07 "PART-1" "15512,14274")
               (:day-07 "PART-2" "12187,14041")
               (:day-08 "PART-1" "sgpnwrsgjdgpdrsg")
               (:day-08 "PART-2" "wrrdpgjdnwgsgjdn")
               (:day-09 "PART-1" 7958330233)
               (:day-09 "PART-2" 8738057346)
               (:day-10 "PART-1" 30468096000)
               (:day-10 "PART-2" 591847776)
               (:day-11 "PART-1" 35083925)
               (:day-11 "PART-2" 133742684096692)
               (:day-12 "PART-1" 0)
               (:day-12 "PART-2" 0))))
    (loop for (package part should-be) in all
          do (print-assert package part should-be))))
