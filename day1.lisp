(defun read-input ()
  (uiop:read-file-lines
    (merge-pathnames #p"day1.txt" *default-pathname-defaults*)))

(defun lines-to-int-array (lines)
  (map 'vector #'parse-integer
    (remove "" lines :test #'string=)))

(defun get-statistics (numbers op)
  (map 'vector (lambda (it) (first it))
    (sort
        (map 'vector
            (lambda (it) `(,it ,(count it numbers)))
          (remove-duplicates numbers))
        op
      :key #'second)))

(defun answer-first ()
  (reduce '*
    (subseq
      (get-statistics
        (lines-to-int-array (read-input)) #'>)
      0 3)))

(defun answer-second ()
  (reduce '*
    (subseq
      (get-statistics
        (lines-to-int-array (read-input)) #'<)
      0 3)))

(print (answer-first))
(print (answer-second))
