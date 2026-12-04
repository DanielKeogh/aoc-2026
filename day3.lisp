;;;; day3.lisp

(in-package #:aoc-2026)

(defun day3-part1 (stream)
  (let ((pairs (make-hash-table :test #'equal))
        (square-count 0))
    (loop for next = (read-line stream nil)
          for row from 0
          while next
          for marks = (loop for c across next
                            for col from 0
                            when (char= #\# c)
                              collect col)
          do (loop for (left . rest) on marks
                   do (loop for right in rest
                            do (push row (gethash (cons left right) pairs (list))))))
    (maphash (lambda (key vals)
               (loop with dist = (- (cdr key) (car key))
                     for (right . rest) on vals
                     do 
                        (loop for left in rest
                              when (= dist (- right left))
                                do (incf square-count))))
             pairs)
    square-count))

(defun read-into-2d-array (stream)
  (let* ((lines (loop for line = (read-line stream nil)
                      while line
                      collect line))
         (arr (make-array (list (length lines) (length (the string (car lines)))) :element-type 'character)))
    (loop for line in lines
          for row from 0
          do (loop for char of-type character across line
                   for col of-type fixnum from 0
                   do (setf (aref arr row col) char)))
    arr))

(defun day3-part2 (stream)
  (declare (optimize (speed 3) (safety 0)))
  (let* ((arr (read-into-2d-array stream))
         (count 0)
         (rows (array-dimension arr 0))
         (cols (array-dimension arr 1)))
    (declare (type (simple-array character (* *)) arr))
    (labels ((tree? (r c) (and (>= r 0) (>= c 0)
                               (< r rows) (< c cols)
                               (char= (aref arr r c) #\#))))
      (dotimes (r1 rows)
        (dotimes (c1 cols)
          (when (tree? r1 c1)
            (loop for r2 from r1 below rows do
              (loop for c2 from (1+ c1) below cols do
                (when (tree? r2 c2)
                  (let* ((rz (- r2 r1))
                         (cz (- c2 c1))
                         (r3 (+ r1 cz))
                         (c3 (- c1 rz))
                         (r4 (+ r2 cz))
                         (c4 (- c2 rz)))
                    (declare (type fixnum r1 c1 r2 c2 r3 c3 r4 c4 rz cz count))
                    (when (and (tree? r3 c3)
                               (tree? r4 c4))
                      (incf count))))))))))
    count))
