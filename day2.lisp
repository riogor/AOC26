(ql:quickload "trivia")

(use-package :trivia)

(defun read-input ()
  (uiop:read-file-string
    (merge-pathnames #p"day2.txt" *default-pathname-defaults*)))

;; This mapping is useful for second part, when i need to sort values like r -> v.
;; And it doesnt break first part.
(defun char-to-int (c)
  (match c
    (#\r 5)
    (#\o 0)
    (#\y 1)
    (#\g 2)
    (#\b 3)
    (#\v 4)
    (_ -1)))

(defun string-to-int (string)
  (map 'list #'char-to-int (coerce string 'list)))

(defun prepend-start (ints)
  (cons 5 ints))

(defun diff-array (ints)
  (map 'list #'- (cdr ints) (butlast ints)))

(defun normalize (ints)
  (map 'list (lambda (it) (mod (+ it 6) 6)) ints))

(defun answer-first ()
  (let* ((ints (prepend-start (string-to-int (read-input))))
         (diffs (normalize (diff-array ints))))
    (+ (reduce '+ diffs) (* (count 0 diffs) 6))))

(defun answer-second ()
  (let* ((ints (prepend-start (string-to-int (read-input))))
         (sints (sort ints #'>))
         (diffs (normalize (diff-array sints))))
    (+ (reduce '+ diffs) (* (count 0 diffs) 6))))

(print (answer-first))
(print (answer-second))
