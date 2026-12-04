;;;; day1.lisp

(in-package #:aoc-2026)

(defun frequencies (seq &key (test #'eql))
  (let ((counts (make-hash-table :test test)))
    (loop for item in seq do
      (incf (gethash item counts 0)))
    counts))

(defun day1 (stream comparer)
  (-<> (loop for next = (read-line stream nil)
             while next
             collect (parse-integer next)) 
    (frequencies <>)
    (alexandria:hash-table-alist <>)
    (sort <> comparer :key #'cdr)
    (subseq <> 0 3)
    (mapcar #'car <>)
    (apply #'* <>)))
