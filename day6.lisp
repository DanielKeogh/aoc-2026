;;;; day6.lisp

(in-package :aoc-2026)

(defun read-graph (stream)
  (let ((g (g:make-undirected-graph)))
    (loop for next = (read-line stream nil)
          while next
          for groups = (str:split "-" next)
          for left = (parse-integer (first groups))
          for rights = (mapcar #'parse-integer (str:split-omit-nulls "," (second groups)))
          do (g:add-vertex g left)
             (dolist (right rights)
               (g:add-vertex g right)
               (g:add-edge-between g left right)))
    g))

(defun find-corners (graph)
  (loop for v in (g:vertices graph)
        when (= 2 (length (g:adjacent-edges graph v)))
          collect v))

(defun find-max-depth (depth-map)
  (loop with max-depth = 0
        with max-val = 0
        for val being the hash-keys of depth-map
          using (hash-value depth)
        do (when (> depth max-depth)
             (setf max-depth depth)
             (setf max-val val))
        finally (return max-val)))

(defun day6-part1 (stream)
  (let* ((g (read-graph stream))
         (corners (find-corners g))
         (q (cl-speedy-queue:make-queue 1000))
         (depth-map (make-hash-table)))

    (dolist (c corners)
      (cl-speedy-queue:enqueue (cons c 0) q))

    (loop until (cl-speedy-queue:queue-empty-p q)
          for (vertex . depth) = (cl-speedy-queue:dequeue q)
          do
             (unless (gethash vertex depth-map)
               (setf (gethash vertex depth-map) depth)
               (dolist (edge (g:adjacent-edges g vertex))
                 (let ((next-v (if (= vertex (g:edge-source edge))
                                   (g:edge-target edge)
                                   (g:edge-source edge))))
                   (cl-speedy-queue:enqueue (cons next-v (1+ depth)) q)))))
    
    (find-max-depth depth-map)))

(defun adj-vertices (g v)
  (loop for edge in (g:adjacent-edges g v)
        collect (if (= (g:edge-source edge) v)
                    (g:edge-target edge)
                    (g:edge-source edge))))

(defun min-by (fn seq)
  (reduce (lambda (kept n)
            (if (< (funcall fn n) (funcall fn kept))
                n kept))
          seq))

(defun find-dimensions (g corner)
  (loop for vert in (adj-vertices g corner)
        collect (append (list corner vert)
                      (loop with visited = (let ((a (make-hash-table)))
                                             (setf (gethash corner a) corner)
                                             a)
                            for v = vert then next
                            for next = (min-by (lambda (x) (length (g:adjacent-edges g x)))
                                               (remove-if (lambda (a)
                                                            (gethash a visited))
                                                          (adj-vertices g v)))
                            for adj = (adj-vertices g next)
                            collect next
                            while (= (length adj) 3)
                            do (setf (gethash v visited) v)))))

(defun find-coord (arr num)
  (loop for row below (array-dimension arr 0) do
    (loop for col below (array-dimension arr 1) do
      (when (= num (aref arr row col))
 ;       (return-from find-coord (list (- 60 col) (+ 26 row)))
        (return-from find-coord (list row col))
        ))))

(defun graph->2darray (g)
  (let* ((corners (find-corners g))
         (visited (make-hash-table))
         (corner (first corners))
         (dimensions (find-dimensions g corner))
         (arr (make-array (mapcar #'length dimensions))))
    
    (loop for v in (first dimensions)
          for col from 0
          do (setf (aref arr 0 col) v
                   (gethash v visited) v))

    (loop for v in (second dimensions)
          for row from 0
          do (setf (aref arr row 0) v
                   (gethash v visited) v))
    (loop for col from 1 below (array-dimension arr 0) do
      (loop for row from 1 below (array-dimension arr 1) do
        (let* ((left (aref arr row (1- col)))
               (up (aref arr (1- row) col))
               (cells (remove-if (lambda (x) (gethash x visited))
                                 (intersection (adj-vertices g left)
                                               (adj-vertices g up))))
               (cell-v (car cells)))
          (setf (aref arr row col) cell-v
                (gethash cell-v visited) cell-v))))
    arr))

(defun transform-point (point a b c a* b* c*)
  (labels ((x (p) (first p))
           (y (p) (second p)))
    (let* ((ux (- (x b) (x a)))
           (uy (- (y b) (y a)))
           (vx (- (x c) (x a)))
           (vy (- (y c) (y a)))
           (dx (- (x point) (x a)))
           (dy (- (y point) (y a)))
           (det (- (* ux vy) (* uy vx))))
      (let ((u (/ (- (* dx vy) (* dy vx)) det))
            (v (/ (- (* ux dy) (* uy dx)) det)))
        (mapcar (lambda (a b c)
                  (+ a
                     (* u (- b a))
                     (* v (- c a))))
                a* b* c*)))))

(defun day6-part2 (stream)
  (let* ((g (read-graph stream))
         (arr (graph->2darray g)))
    (transform-point (find-coord arr 2026)
                     (find-coord arr 1)
                     (find-coord arr 2)
                     (find-coord arr 3)
                     '(47 30)
                     '(29 59)
                     '(56 35))))
