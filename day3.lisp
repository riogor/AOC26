(ql:quickload "trivia")
(ql:quickload "iterate")

(use-package :trivia)
(use-package :iterate)

(defun read-input ()
  (uiop:read-file-lines
    (merge-pathnames #p"day3.txt" *default-pathname-defaults*)))

(defun char-to-int (c)
  (match c
    (#\# 1)
    (#\. 0)
    (_ :error)))

(defun input-to-2d-int (lines)
  (map 'list (lambda (it) (map 'list #'char-to-int (coerce it 'list))) lines))

(defun at (arr i j)
  (if (and (>= i 0) (>= j 0) (< i *n*) (< j *m*))
      (nth j (nth i arr)) 0))

(defun check-square (arr i j d tw)
  (* (at arr i j)
     (at arr (+ i tw) (+ j d (- tw)))
     (at arr (+ i d (- tw)) (+ j (- tw)))
     (at arr (+ i d) (+ j d (* (- tw) 2)))))

(defun square-summator (ints i j)
  (reduce '+ (iter (for d from 1 to (max *n* *m*))
               (collect (check-square ints i j d 0)))))

(defun square-tw-summator (ints i j)
  (reduce '+ (iter (for d from 1 to (max *n* *m*))
               (collect (reduce '+ (iter (for tw below d)
                                     (collect (check-square ints i j d tw))))))))

(defun main-loop (arr summator)
  (reduce '+ (iter (for i below *n*)
               (collect (reduce '+ (iter (for j below *m*)
                                     (collect (if (= (at arr i j) 1)
                                                  (funcall summator arr i j) 0))))))))

(defun answer-first ()
  (let* ((ints (input-to-2d-int (read-input))))
    (setf *n* (length ints))
    (setf *m* (length (car ints)))
    (main-loop ints #'square-summator)))

(defun answer-second ()
  (let* ((ints (input-to-2d-int (read-input))))
    (setf *n* (length ints))
    (setf *m* (length (car ints)))
    (main-loop ints #'square-tw-summator)))

(defvar *n* 0)
(defvar *m* 0)

(print (answer-first))
(print (answer-second))
