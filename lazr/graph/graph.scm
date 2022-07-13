;;;; Adjacency list implementation.
;;;
;;; This implementation can store any data as a vertex.
(define-record-type
  <adjl>
  ;; Percent sign means "private-ish" in Scheme.
  (%make-adjl vertex-list)
  adjl?
  (vertex-list %adjl-vertices adjl-vertices-set!))

;;; Make a new adjacency list
(define (make-adjl)
  (%make-adjl (list)))

;;; Allocate a copy of the adjacency list given
(define (adjl-copy graph)
  (%make-adjl (copy-tree (%adjl-vertices graph))))

;;; Get every vertex from an adjacency list
(define (adjl-vertices graph)
  (map car (%adjl-vertices graph)))

;;; Throws an error if the graph isn't an adjacency list
(define (adjl-or-throw graph)
  (if (not (adjl? graph))
    (error 'not-an-adjacency-list graph)))

;;; Returns whether or not the value given exists in the graph
(define (adjl-vertex? graph vertex)
  ;; Conveniently, this is actually the most basic
  ;; call that everything makes, so let's check if the
  ;; graph is an adjacency list here.
  (adjl-or-throw graph)
  (true? (member vertex (adjl-vertices graph))))

;;; Return the list of neighbors for the vertex in the graph
(define (adjl-vertex-neighbors graph vtx)
  (if (adjl-vertex? graph vtx)
    (assoc-ref (%adjl-vertices graph) vtx)))

;;; Add a new vertex with no neighbors
(define (adjl-vertex-add! graph vtx)
  (if (not (adjl-vertex? graph vtx))
    (adjl-vertices-set! graph
                        (acons vtx '() (%adjl-vertices graph)))))

;; In this implementation, arrows are directed edges, and
;; undirected edges are simulated by having an arrow in
;; each direction.
(define (adjl-arrow-add! graph from to)
  (adjl-vertex-add! graph from)
  (adjl-vertex-add! graph to)
  (adjl-vertices-set! graph
                      (assoc-set! (%adjl-vertices graph)
                                  from (cons to (assoc-ref (%adjl-vertices graph) from)))))

;;; Is there an arrow going between from and to?
(define (adjl-arrow? graph from to)
  (true? (member to (adjl-vertex-neighbors graph from))))

;;; Remove an arrow between the two if it exists.
(define (adjl-arrow-remove! graph from to)
  (if (adjl-arrow? graph from to)
    (adjl-vertices-set!
      graph
      (assoc-set!
        (%adjl-vertices graph)
        from (delete1! to (assoc-ref from (%adjl-vertices graph)))))))

;;; Remove all arrows going from 'from' to 'to'.
(define (adjl-arrow-disconnect! graph from to)
  (if (adjl-arrow? graph from to)
    (adjl-vertices-set! graph
                        (assoc-set! (%adjl-vertices graph)
                                    from (delete to (assoc-ref from (%adjl-vertices graph)))))))

;;; Add an edge between a and b.
;;; This adds two arrows going between the two.
(define (adjl-edge-add! graph a b)
  (adjl-arrow-add! graph a b)
  (adjl-arrow-add! graph b a))

(define (adjl-edge? graph a b)
  (and (adjl-arrow? graph a b)
       (adjl-arrow? graph b a)))

(define (adjl-edge-remove! graph a b)
  (adjl-arrow-remove! graph a b)
  (adjl-arrow-remove! graph b a))

(define (adjl-vertex-remove! graph vtx)
  (when (adjl-vertex? graph vtx)
    (adjl-vertices-set! graph
                        (assoc-remove! vtx (%adjl-vertices graph)))
    (for-each (lambda (othervtx)
                (adjl-arrow-remove! graph othervtx vtx))
              (%adjl-vertices graph))))

;;; Here is the actual implementation of the transpose.
(define (adjl-transpose graph)
  ;; Fold over the assoc list, building the new graph
  (fold
    (lambda (vtx ng)
      (for-each
        (lambda (to)
          (adjl-arrow-add! ng to vtx))
        (adjl-vertex-neighbors graph vtx))
      ng)
    (make-adjl)
    (adjl-vertices graph)))

;;; Generic breadth-first search given an adjacency list.
;;; This is actually quite useful. `adjl-distances`
;;; below is calculated using this.
(define (adjl-breadth-first f graph from-vec)
  (let ((searched '()))
    ;; inner breadth first search
    (let loop ((queue (list from-vec)))
      (if (not (null? queue))
        (begin
          (f (car queue))
          (set! searched (append searched (list (car queue))))
          (set! queue
            (append queue
                    (filter
                      (lambda (to)
                        (not (or (memv to searched)
                                 (memv to queue))))
                      (adjl-vertex-neighbors graph (car queue)))))
          (loop (cdr queue)))))))

(define (adjl-distances graph from)
  (let ((distances (list (cons from 0)))
        (current-dist 0))
    (adjl-breadth-first
      (lambda (vertex)
        (let [(neighbors
                (filter
                  (lambda (neighbor)
                    (not (assv neighbor distances)))
                  (adjl-vertex-neighbors graph vertex)))]
          (unless (null? neighbors)
            (set! current-dist (+ current-dist 1))
            ;; Add the neighbors and their distances
            (for-each
              (lambda (neighbor)
                (set! distances
                  (assoc-set! distances neighbor current-dist)))
              neighbors))))
      graph from)
    distances))

;; Return a new graph that is the square of this graph
(define (adjl-square graph)
  (let ((new-graph (adjl-copy graph))
        ;; Get us a distance map by mapping our distance function
        ;; over all the vertices in the graph
        (dist-map
          (map (lambda (vertex)
                 (cons vertex (adjl-distances graph vertex)))
               (adjl-vertices graph))))

    ;; For each distance list in the total map...
    (for-each
      ;; Add edges to the new graph that are two away
      (lambda (distances)
        (for-each
          (lambda (to-vertex)
            (adjl-arrow-add! new-graph (car distances) (car to-vertex)))
          (filter
            (lambda (distance-pair)
              (eqv? 2 (cdr distance-pair)))
            (cdr distances))))
      dist-map)

    new-graph))

;;;; Incidence matrix.
;;; This stores a bitvector which is treated like a matrix.
(define-record-type
  <incdm>
  (%make-incdm vertices edges)
  incdm?
  (vertices incdm-vertices incdm-vertices-set!)
  (edges incdm-edges incdm-edges-set!))

(define (make-incdm num-vertices)
  (%make-incdm
    (make-vector num-vertices #f)
    (make-bitmatrix num-vertices num-vertices)))

(define (vector-grow vec)
  (let [(new-vec
          (make-vector (* 2 (vector-length vec))))]
    (vector-copy! new-vec 0 vec)
    new-vec))

(define (incdm-vertex-index graph vertex)
  (vector-index (lambda (x) (equal? vertex x)) (incdm-vertices graph)))

(define (incdm-vertex-add! graph vertex)
  (let [(vtcs (incdm-vertices graph))]
    (if [vector-ref vtcs (- (vector-length vtcs) 1)]
      (incdm-vertices-set! graph (vector-grow vtcs)))
    (vector-set! (incdm-vertices graph)
      (vector-skip true? (incdm-vertices graph))
      vertex)))

(define (incdm-arrow-add! graph from to)
  (let [(from-idx (incdm-vertex-index graph from))
        (to-idx (incdm-vertex-index graph to))]
    (if (and from-idx to-idx)
       (bitmatrix-set! (incdm-edges graph) from-idx to-idx #t))))

(define (incdm-arrow? graph from to)
  (let [(from-idx (incdm-vertex-index graph from))
        (to-idx (incdm-vertex-index graph to))]
    (bitmatrix-ref (incdm-edges graph) from-idx to-idx)))

(define (incdm-copy graph)
  (%make-incdm (vector-copy (incdm-vertices graph))
               (bitmatrix-copy (incdm-edges graph))))

(define (incdm-transpose graph)
  (incdm-edges-set!
    graph
    (let [(new-edges (bitmatrix-copy (incdm-edges graph)))]
      (bitmatrix-for-each
        (lambda (data row col)
          (bitmatrix-set! new-edges col row data))
        (incdm-edges graph)))))

(define (incdm-square graph)
  (let [(new-graph (incdm-copy graph))]
    (vector-for-each
      (lambda (i v)
        (let [(neighbors (bitmatrix-row-idxs (incdm-edges graph) i))]
          (for-each
            (lambda (n)
              (let [(second-neighbors (bitmatrix-row-idxs (incdm-edges graph) n))]
                (for-each
                  (lambda (s)
                    (bitmatrix-set! (incdm-edges new-graph) i s #t))
                  second-neighbors)))
            neighbors)))
      (incdm-vertices graph))
    new-graph))
