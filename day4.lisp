;;;; day4.lisp

(in-package #:aoc-2026)

(defun is-recurring (line len)
  (loop with arr = (make-array (list len) :initial-element nil)
        for batch from 0 below (length line) by len
        always (loop for i from batch below (length line)
                     for j from 0 below len
                     for char = (aref line i)
                     always (or (char= #\? char)
                                (if (null (aref arr j))
                                    (setf (aref arr j) char)
                                    (char= (aref arr j) char))))))

(defun day4-minimize-instructions (line)
  (loop for len from 1 to (length line)
        when (is-recurring line len)
          do (return len)))

(defun day4-part1 (stream)
  (loop for line = (read-line stream nil)
        while line
        sum (day4-minimize-instructions line)))

(defun day4-part2 (stream)
  (day4-minimize-instructions
   (with-output-to-string (in-stream)
     (loop for line = (read-line stream nil)
           while line
           do (write-string line in-stream)))))
