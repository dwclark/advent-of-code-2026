;;translating: https://topaz.github.io/paste/#XQAAAQBMBAAAAAAAAAAiEkaK0TVWou9E0SX4DLyfbSlmXbfvekR/QYWdqHWTVGQXnzwsUsJDZNzxPBSc0hjHLG5cuUM2z0YZG6ns5lnRpumOEomMRK3yrnLdw2N+IKy0KhEdZwcdd+ciwauHUl9HgXJ4ncJXQ24/7XxmkGv1ajQbXIsOdSKpz3uKq5NJKgfFYG303hyBLFeQomEBKHla0E8oAMeE/MH4/r8yaTNDvfUQTEnizw1e0rNksyTd2IqvHYx28+uM75U5JqItUQzG1Jt9VZeQqVr5diiT7g7LHTniEuM1SbQ7fL4X16Ufc5styXs/s63LhpSg7YoPhhM5CwJSWGiSvfZpyNOBD/57of9R46hBPffHNRoWikCzGzau2ABbWI9ugxiVYpsXeuKALKO4W67gLXBTxOlbsimn7K3S/5A0PHr6Ya10oAxNMZrxne/aBG7HO43SgxLjdb3QtVC2IoOqz/3WmJIdwQXiL7jF5zS3UwqDD70dezZI8mWDjXSSk1W9SKLLkO3QwS6v85AHnIXNTko1X/uYoj53vHakDVDG8u9Pc2mDHMFTwI0Mz9/RlxQxNdiyChpXOqJyHw5G3UH1QZ+8TXgwKyQCfj/8f1FVZFnzvyHseCfPaAs2T9RiRnsKEFIiAJnmtEP2wE+CGAQjcQEAQ7ArKXxEcdpvuAvr03mlVPklwoNYDPYnkW27UoMyRVKx+NOZyVTa5zWiX9IZvJryQsgmlBa8mLbP/h8FCw==

(defpackage :translate-python
  (:use :cl)
  (:import-from :utils #:read-day-file #:cons+ #:hashes->alists)
  (:import-from :split-sequence #:split-sequence)
  (:import-from :cl-containers #:make-container #:basic-queue #:enqueue #:dequeue #:empty-p)
  (:import-from :alexandria #:hash-table-alist #:alist-hash-table)
  (:export #:part-1 #:part-2))

(in-package :translate-python)

(declaim (optimize (debug 3) (speed 0) (safety 3)))

(defconstant left -1)
(defconstant right 1)
(defconstant up -1000)
(defconstant down 1000)
(defparameter directions `(,left ,right ,up ,down))
(defparameter recursives nil)
(defparameter mundanes nil)
(defparameter doors nil)
(defparameter steps nil)

(defun parse (list-lines)
  (loop with ret = (make-hash-table)
        for row from 0
        for line in list-lines
        do (loop for col from 0
                 for x across line
                 do (if (not (char= #\# x))
                        (setf (gethash (+ col (* row down)) ret) x)))
        finally (return ret)))

(defun flatten (room doors steps arg-direction)
  (let ((distances (make-hash-table :test 'equal))
        (todo (make-container 'basic-queue :initial-contents (list (list (gethash arg-direction doors) arg-direction 0)))))

    (loop while (not (empty-p todo))
          do (destructuring-bind (pos direction cost) (dequeue todo)
               (when (not (gethash (cons pos direction) distances))
                 (setf (gethash (cons pos direction) distances) cost)
                 (if (gethash pos room)
                     (loop for delta being the hash-keys in (gethash direction (gethash (gethash pos room) steps)) using (hash-value cost-to-add)
                           do (enqueue todo (list (+ pos delta) (- delta) (+ cost cost-to-add)))))))
          finally (return (loop with ret = (make-hash-table)
                                for delta being the hash-keys in doors using (hash-value p)
                                do (if (gethash (cons (+ delta p) (- delta)) distances)
                                       (setf (gethash delta ret) (gethash (cons (+ delta p) (- delta)) distances)))
                                finally (return ret))))))
                                       

(defun solve (day)
  (let* ((split (remove-if #'null (split-sequence "" (read-day-file day) :test #'string=)))
         (recursives (make-hash-table))
         (mundanes (make-hash-table))
         (side-length (length (second split)))
         (doors (loop with ret = (make-hash-table)
                      for dir in directions
                      do (setf (gethash dir ret) (* (floor side-length  2) (+ right down dir)))
                      finally (return ret)))
         (steps (let ((step-table (make-hash-table)))
                  (setf (gethash #\. step-table)
                        (loop with dir-table = (make-hash-table)
                              for dir in directions
                              do (setf (gethash dir dir-table)
                                       (loop with e-table = (make-hash-table)
                                             for e in directions
                                             do (if (/= e dir)
                                                    (setf (gethash e e-table) 1))
                                             finally (return e-table)))
                              finally (return dir-table)))
                  step-table)))
    
    (loop for (room-lines recurse-lines mundane-lines) on split by #'cdddr
          do (let ((name (char (car room-lines) 6)))
               (setf (gethash name recursives) (parse recurse-lines))
               (setf (gethash name mundanes) (parse mundane-lines))))
    
    (loop for rooms in (cons mundanes (make-list 9 :initial-element recursives))
          do (setf steps (loop with new-room = (make-hash-table)
                               for room being the hash-keys in rooms
                               do (setf (gethash room new-room)
                                        (loop with new-direction = (make-hash-table)
                                              for direction in directions
                                              do (setf (gethash direction new-direction)
                                                       (flatten (gethash room rooms) doors steps direction))
                                              finally (return new-direction)))
                               finally (return new-room))))

    (let* ((t-room (gethash #\T steps))
           (on-left (gethash left t-room))
           (on-right (gethash right on-left)))
      (1- on-right))
    
    ))
               
      
