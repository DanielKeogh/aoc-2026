;;;; utils.lisp

(in-package #:aoc-2026)

(defun get-file-path (file)
  (multiple-value-bind (a b system-path)
        (asdf:locate-system :aoc-2026)
    (declare (ignore a b))
    (merge-pathnames file system-path)))

(defmacro aoc-input ((stream name) &body body)
  `(with-open-file (,stream (get-file-path
                             (merge-pathnames
                              (merge-pathnames ,name (make-pathname :type "txt"))
                              "data/")))
     (progn ,@body)))
