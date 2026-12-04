;;;; utils.lisp

(in-package #:aoc-2026)

(defun day2-part1 (stream sort-fn)
  (loop for next = (read-char stream nil)
        for pos = 0 then next-pos
        for next-pos = (position char "roygbv")
        while next-pos
        for diff = (if (= next-pos pos) 6 (mod (- (+ 6 next-pos) pos) 6))
        sum diff))

(defun day2-part2 (stream)
  (loop for next = (read-char stream nil)
        for pos = 0 then next-pos
        for next-pos = (position char "roygbv")
        while next-pos
        count next-pos into foo
        finally (return (- (* foo 6) 5))))
