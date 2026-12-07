;;;; aoc-2026.asd

(asdf:defsystem #:aoc-2026
  :description "Advent of Code 2026 solutions"
  :author "Daniel Keogh"
  :version "0.0.1"
  :serial t
  :components ((:file "package")
               (:file "utils")
               (:file "day1")
               (:file "day2")
               (:file "day3")
               (:file "day4")
               (:file "day5")
               (:file "day6")
               (:file "day7"))
  :depends-on (:arrow-macros :alexandria :str :cl-speedy-queue :com.danielkeogh.graph :parse-number))
