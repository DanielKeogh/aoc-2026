;;;; day7.lisp

(in-package #:aoc-2026)

(defun day7 (stream)
  (let* ((point-vars (make-hash-table :test 'equal))
         (assertions
           (with-output-to-string (out)
             (loop for next = (read-line stream nil)
                   while next
                   do
                      (multiple-value-bind (start end starts ends)
                          (cl-ppcre:scan "(.+) is between (.+) and (.+)" next)
                        (when (and start end)
                          (let ((s1 (subseq next (aref starts 0) (aref ends 0)))
                                (s2 (subseq next (aref starts 1) (aref ends 1)))
                                (s3 (subseq next (aref starts 2) (aref ends 2))))
                            (setf (gethash s1 point-vars) s1)
                            (setf (gethash s2 point-vars) s2)
                            (setf (gethash s3 point-vars) s3)
                            (format out "~%(assert (= ~a (coord/ (coord+ ~a ~a) 2)))" s1 s2 s3))))

                      (multiple-value-bind (start end starts ends)
                          (cl-ppcre:scan "(.+) is (.+),(.+) from (.+)" next)
                        (when (and start end)
                          (let ((s1 (subseq next (aref starts 0) (aref ends 0)))
                                (x (parse-integer next :start (aref starts 1) :end (aref ends 1)))
                                (y (parse-integer next :start (aref starts 2) :end (aref ends 2)))
                                (s2 (subseq next (aref starts 3) (aref ends 3))))
                            (setf (gethash s1 point-vars) s1)
                            (setf (gethash s2 point-vars) s2)

                            (format out "~%(assert (= ~a (coord+ (coord ~a ~a) ~a)))" s1 x y s2))))
                      (multiple-value-bind (start end starts ends)
                          (cl-ppcre:scan "(.+) is at (.+),(.+)" next)
                        (when (and start end)
                          (let ((s1 (subseq next (aref starts 0) (aref ends 0)))
                                (x (parse-integer next :start (aref starts 1) :end (aref ends 1)))
                                (y (parse-integer next :start (aref starts 2) :end (aref ends 2))))
                            (setf (gethash s1 point-vars) s1)
                            (format out "~%(assert (= ~a (coord ~a ~a)))" s1 x y)))))))
         (text (format nil "
(declare-datatype Coord ((coord (x Real) (y Real))))

(define-fun coord+ ((a Coord) (b Coord)) Coord
   (coord (+ (x a) (x b)) (+ (y a) (y b))))

(define-fun coord/ ((a Coord) (b Real)) Coord
   (coord (/ (x a) b) (/ (y a) b)))

~{~%(declare-const ~a Coord)~}

~a

(check-sat)
(get-value (SHOVEL))
(get-value (X))
"
                       (alexandria:hash-table-values point-vars)
                       assertions))
         (z3-out (uiop:run-program '("z3" "-in" "-smt2")
                             :input (make-string-input-stream text)
                             :output :string)))
    (values
     (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "SHOVEL \\(coord (.+) (\\d+\\.\\d+)\\)" z3-out)
       (declare (ignore match))
       (format nil "~{~a~^,~}" (map 'list (lambda (x) (-> x parse-number:parse-number floor)) groups)))
     (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "X \\(coord (.+) (\\d+\\.\\d+)\\)" z3-out)
       (declare (ignore match))
       (format nil "~{~a~^,~}" (map 'list (lambda (x) (-> x parse-number:parse-number floor)) groups))))))
