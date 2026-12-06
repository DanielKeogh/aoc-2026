;;;; day5.lisp

(in-package #:aoc-2026)


(defun parse-cmd (str)
  (cond ((equal "oct" str) (lambda (x) (parse-integer (format nil "~O" x))))
        ((equal "bksp" str) (lambda (x) (floor x 10)))
        ((str:starts-with? "/" str)
         (let ((n (parse-integer str :start 1)))
           (lambda (x) (floor x n))))
        ((str:starts-with? "*" str)
         (let ((n (parse-integer str :start 1)))
           (lambda (x) (* x n))))
        ((str:contains? "->" str)
         (let* ((nums (cl-ppcre:all-matches-as-strings "\\d+" str))
                (n1 (first nums))
                (n2 (second nums)))
           (lambda (x) (parse-integer (str:replace-all n1 n2 (format nil "~a" x))))))
        (t (let ((n (parse-integer str))
                 (e (expt 10 (length str))))
             (lambda (x) (+ n (* e x)))))))

(defun day5-part1 (stream)
  (-<> (read-line stream)
    (str:split-omit-nulls " " <>)
    (mapcar (lambda (x) (parse-cmd (str:trim x :char-bag '(#\[ #\])))) <>)
    (let ((fns <>)
          (numbers (make-hash-table)))
      (labels ((app (num depth)
                 (setf (gethash num numbers) num)
                 (when (< depth 3)
                   (loop for fn in fns do
                     (app (funcall fn num) (1+ depth))))))
        (app 0 0))
      (loop for x being the hash-value of numbers
            sum x))))

(defun day5-part2 (stream)
  (-<> (read-line stream)
    (str:split-omit-nulls " " <>)
    (mapcar (lambda (x) (parse-cmd (str:trim x :char-bag '(#\[ #\])))) <>)
    (let ((fns <>)
          (numbers (make-hash-table))
          (q (cl-speedy-queue:make-queue 10000)))
      (cl-speedy-queue:enqueue 0 q)
      (loop until (cl-speedy-queue:queue-empty-p q)
            for next = (cl-speedy-queue:dequeue q)
            do
               (loop for fn in fns
                     for new = (funcall fn next)
                     unless (or (> new 9999)
                                (gethash new numbers))
                       do (setf (gethash new numbers) new)
                          (cl-speedy-queue:enqueue new q)))

      (loop for x being the hash-value of numbers
            sum x))))
