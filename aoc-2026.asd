;;;; aoc-2026.asd

(asdf:defsystem #:aoc-2026
  :description "Describe aoc-2026 here"
  :author "Your Name <your.name@example.com>"
  :license  "Specify license here"
  :version "0.0.1"
  :serial t
  :components ((:file "package")
               (:file "utils")
               (:file "day1")
               (:file "day2")
               (:file "day3")
               (:file "day4")
               (:file "day5"))
  :depends-on (:arrow-macros :alexandria :str :cl-speedy-queue :com.danielkeogh.graph))
