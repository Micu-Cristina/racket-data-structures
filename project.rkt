#lang racket
(require racket/match)
(provide (all-defined-out))

;; Pairing heap basics.
;; Return an empty pairing heap.
(define empty-ph '())

;; Build a pairing heap from a single value.
(define (value->ph value)
  ;; Wrap the value as the heap root.
  (list value))

;; Check whether a pairing heap is empty.
(define (ph-empty? ph)
  ;; Use the empty list as the empty heap marker.
  (if (null? ph)
      #t
      #f))

;; Get the root of a pairing heap or #f if empty.
(define (ph-root ph)
  ;; Return the first element when present.
  (if (ph-empty? ph)
      #f
      (car ph)))

;; Get the subtrees of a pairing heap or #f if empty.
(define (ph-subtrees ph)
  ;; Return all children after the root.
  (if (ph-empty? ph)
      #f
      (cdr ph)))

;; Merge two max pairing heaps.
(define (merge-heaps ph1 ph2)
  ;; Handle empty heaps first, then attach the smaller root as child.
  (cond
    ((ph-empty? ph1) ph2)
    ((ph-empty? ph2) ph1)
    ((> (ph-root ph1) (ph-root ph2))
     ;; Root of ph1 stays on top, ph2 becomes first child.
     (cons (ph-root ph1) (cons ph2 (ph-subtrees ph1))))
    ((< (ph-root ph1) (ph-root ph2))
     ;; Root of ph2 stays on top, ph1 becomes first child.
     (cons (ph-root ph2) (cons ph1 (ph-subtrees ph2))))
    (else
     ;; Equal roots: keep ph1 on top, attach ph2 as child.
     (cons (ph-root ph1) (cons ph2 (ph-subtrees ph1))))))

;; Build a merge function from a comparator.
(define merge-with
  (lambda (comp)
    (lambda (ph1 ph2)
      ;; Handle empties, then choose root by comparator.
      (cond
        ((ph-empty? ph1) ph2)
        ((ph-empty? ph2) ph1)
        (else
         (cond
           ((comp (ph-root ph1) (ph-root ph2))
            ;; ph1 wins, ph2 becomes a child.
            (cons (ph-root ph1) (cons ph2 (ph-subtrees ph1))))
           ((comp (ph-root ph2) (ph-root ph1))
            ;; ph2 wins, ph1 becomes a child.
            (cons (ph-root ph2) (cons ph1 (ph-subtrees ph2))))
           (else
            ;; Equal roots: keep ph1 on top.
            (cons (ph-root ph1) (cons ph2 (ph-subtrees ph1))))))))))

;; Merge for max pairing heaps.
(define merge-max merge-heaps)

;; Merge for min pairing heaps.
(define merge-min
  ;; Reuse merge-with using a less-than comparator.
  (merge-with <))

;; Merge for max pairing heaps of (name . rating) pairs.
(define merge-max-rating
  ;; Compare pairs by rating.
  (merge-with (lambda (a b) (> (cdr a) (cdr b)))))

;; Insert a value into a pairing heap using a given merge.
(define (ph-insert merge-fn value ph)
  ;; Merge the current heap with a singleton heap.
  (merge-fn ph (value->ph value)))

;; Build a pairing heap by inserting list values right-to-left.
(define (list->ph merge-fn values)
  ;; Recurse on the list to insert from the end.
  (if (null? values)
      empty-ph
      (ph-insert merge-fn (car values) (list->ph merge-fn (cdr values)))))

;; Two-pass merge from left to right using a given merge.
(define (two-pass-merge-left-right merge-fn phs)
  ;; First pass: merge heaps in pairs from the left.
  (define (merge-pairs-left-right merge-fn heap-list acc)
    (cond
      ((null? heap-list) (reverse acc))
      ((null? (cdr heap-list)) (reverse (cons (car heap-list) acc)))
      (else (merge-pairs-left-right merge-fn
                                    (cddr heap-list)
                                    (cons (merge-fn (car heap-list) (cadr heap-list)) acc)))))
  ;; Second pass: merge the intermediate results in a chain.
  (define (merge-chain-left-right merge-fn heap-list acc)
    (cond
      ((null? heap-list) acc)
      ((null? (cdr heap-list)) (merge-fn acc (car heap-list)))
      (else (merge-chain-left-right merge-fn
                                    (cdr heap-list)
                                    (merge-fn acc (car heap-list))))))
  ;; Start with an empty heap or process the two passes.
  (if (null? phs)
      empty-ph
      (merge-chain-left-right
       merge-fn
       (cdr (merge-pairs-left-right merge-fn phs '()))
       (car (merge-pairs-left-right merge-fn phs '())))))

;; Delete the root of a pairing heap using a given merge.
(define (ph-delete-root merge-fn ph)
  ;; Remove the root and merge its children.
  (if (ph-empty? ph)
      #f
      (two-pass-merge-left-right merge-fn (ph-subtrees ph))))

;; Two-pass merge from right to left for max heaps.
(define (two-pass-merge-right-left phs)
  ;; Merge pairs starting from the right end.
  (define (merge-pairs-right-left heap-list)
    (cond
      ((null? heap-list) '())
      ((null? (cdr heap-list)) heap-list)
      (else
       (cons (merge-heaps (car (reverse heap-list)) (cadr (reverse heap-list)))
             (merge-pairs-right-left (reverse (cddr (reverse heap-list))))))))
  ;; Merge the resulting list from right to left.
  (define (merge-chain-right-left heap-list)
    (cond
      ((null? heap-list) empty-ph)
      ((null? (cdr heap-list)) (car heap-list))
      (else
       (merge-heaps (merge-chain-right-left (reverse (cdr (reverse heap-list))))
                    (car (reverse heap-list))))))
  ;; Run the two passes if the list is not empty.
  (if (null? phs)
      empty-ph
      (merge-chain-right-left (merge-pairs-right-left phs))))

;; Merge heaps in knock-out tournament style for max heaps.
(define (tournament-merge phs)
  ;; Merge adjacent pairs and keep leftovers.
  (define (merge-pairs heap-list)
    (cond
      ((null? heap-list) '())
      ((null? (cdr heap-list)) heap-list)
      (else
       (cons (merge-heaps (car heap-list) (cadr heap-list))
             (merge-pairs (cddr heap-list))))))
  ;; Repeatedly merge pairs until one heap remains.
  (define (merge-tournament heap-list)
    (if (null? (cdr heap-list))
        (car heap-list)
        (merge-tournament (merge-pairs heap-list))))
  ;; Only start the tournament if there is at least one heap.
  (if (null? phs)
      empty-ph
      (merge-tournament phs)))

;; Movie structure for the film-processing tasks.
(define-struct movie (name rating genre duration others) #:transparent)

;; Create a movie from a 5-element list.
(define (list->movie lst)
  ;; Expand the list into the movie constructor.
  (apply make-movie lst))

;; Mark a movie as seen by updating its metadata.
(define (mark-as-seen movie-item)
  ;; Add 'seen to the front of the others field.
  (struct-copy movie movie-item [others (cons 'seen (movie-others movie-item))]))

;; Mark movies as seen based on a list of names.
(define (mark-as-seen-from-list movies seen-names)
  ;; Map over all movies and update those found in seen-names.
  (map (lambda (movie-item)
         ;; Check if the movie name appears in the seen list.
         (if (not (null? (filter (lambda (seen-name) (eq? (movie-name movie-item) seen-name))
                                 seen-names)))
             ;; Mark as seen when the name matches.
             (struct-copy movie movie-item [others (cons 'seen (movie-others movie-item))])
             ;; Leave unchanged otherwise.
             movie-item))
       movies))

;; Extract the names of all seen movies.
(define (extract-seen movies)
  ;; Keep only the names produced by the map.
  (filter (lambda (name) (not (eq? name #f)))
          (map (lambda (movie-item)
                 ;; Check if 'seen is in the others list.
                 (if (not (null? (filter (lambda (flag) (eq? flag 'seen))
                                         (movie-others movie-item))))
                     ;; Return the name when seen.
                     (movie-name movie-item)
                     ;; Return #f for unseen movies.
                     #f))
               movies)))

;; Compute average ratings for seen and unseen movies.
(define (rating-stats movies)
  ;; Fold once to collect seen and unseen rating lists.
  (define rating-lists
    (foldl (lambda (movie-item acc)
             ;; Unpack the accumulator lists.
             (define seen-ratings (car acc))
             (define unseen-ratings (cdr acc))
             (define rating (movie-rating movie-item))
             (define is-seen (not (null? (filter (lambda (flag) (eq? flag 'seen))
                                                 (movie-others movie-item)))))
             ;; Add the rating to the proper list.
             (if is-seen
                 (cons (cons rating seen-ratings) unseen-ratings)
                 (cons seen-ratings (cons rating unseen-ratings))))
           (cons '() '())
           movies))
  ;; Extract the two rating lists.
  (define seen-ratings (car rating-lists))
  (define unseen-ratings (cdr rating-lists))
  ;; Compute averages, defaulting to 0 for empty lists.
  (define avg-seen (if (null? seen-ratings) 0 (/ (apply + seen-ratings) (length seen-ratings))))
  (define avg-unseen (if (null? unseen-ratings) 0 (/ (apply + unseen-ratings) (length unseen-ratings))))
  ;; Return the pair of averages.
  (cons avg-seen avg-unseen))

;; Extract (name . rating) pairs from a movie list.
(define (extract-name-rating movies)
  ;; Map each movie to a (name . rating) pair.
  (map (lambda (movie-item)
         (cons (movie-name movie-item) (movie-rating movie-item)))
       movies))

;; Build a max pairing heap of (name . rating) pairs.
(define (make-rating-ph movies)
  ;; Insert pairs from right to left using merge-max-rating.
  (foldr (lambda (movie-item ph)
           (merge-max-rating ph (value->ph (cons (movie-name movie-item) (movie-rating movie-item)))))
         empty-ph
         movies))

;; Check if a appears before b in a list (or equals b).
(define (before? a b items)
  ;; Use findf and index-of to compare order.
  (cond
    ((equal? a b) #t)
    ((and (findf (lambda (x) (equal? x a)) items)
          (not (findf (lambda (x) (equal? x b)) items))) #t)
    ((and (not (findf (lambda (x) (equal? x a)) items))
          (findf (lambda (x) (equal? x b)) items)) #f)
    ((and (not (findf (lambda (x) (equal? x a)) items))
          (not (findf (lambda (x) (equal? x b)) items))) #f)
    ((< (index-of items (findf (lambda (x) (equal? x a)) items))
        (index-of items (findf (lambda (x) (equal? x b)) items))) #t)
    (else #f)))

;; Build a heap ordered by genre priority.
(define (make-genre-ph movies genres)
  ;; Local merge that chooses roots by a custom comparator.
  (define merge-by-genre
    (lambda (comp)
      (lambda (ph1 ph2)
        ;; Handle empties, then use the comparator on roots.
        (cond
          ((ph-empty? ph1) ph2)
          ((ph-empty? ph2) ph1)
          (else
           (if (comp (ph-root ph1) (ph-root ph2))
               (cons (ph-root ph1) (cons ph2 (ph-subtrees ph1)))
               (cons (ph-root ph2) (cons ph1 (ph-subtrees ph2)))))))))
  ;; Comparator based on the genre order list.
  (define combine-heaps
    (merge-by-genre (lambda (a b)
                      (before? (movie-genre a) (movie-genre b) genres))))
  ;; Insert movies from right to left.
  (foldr (lambda (movie-item ph)
           (combine-heaps ph (value->ph movie-item)))
         empty-ph
         movies))

;; Select the best k movies using a comparator.
(define (best-k comparator movies k)
  ;; Build a pairing heap based on the comparator.
  (let* ((merge-fn (merge-with comparator))
         (movie-heap (list->ph merge-fn movies)))
    ;; Extract the best k roots using named let.
    (let loop ((current-heap movie-heap)
               (remaining k)
               (acc '()))
      (cond
        ((or (zero? remaining) (ph-empty? current-heap)) (reverse acc))
        (else
         (loop (ph-delete-root merge-fn current-heap)
               (sub1 remaining)
               (cons (ph-root current-heap) acc)))))))

;; Best k movies by rating.
(define (best-k-rating movies k)
  ;; Use a comparator that prefers larger ratings.
  (best-k (lambda (a b) (> (movie-rating a) (movie-rating b)))
          movies
          k))

;; Best k movies by shortest duration.
(define (best-k-duration movies k)
  ;; Use a comparator that prefers smaller total duration.
  (best-k
   (lambda (first-movie second-movie)
     (let* ((first-duration (movie-duration first-movie))
            (second-duration (movie-duration second-movie))
            (first-hours (car first-duration))
            (first-minutes (cadr first-duration))
            (second-hours (car second-duration))
            (second-minutes (cadr second-duration)))
       ;; Compare total minutes for both movies.
       (< (+ (* 60 first-hours) first-minutes)
          (+ (* 60 second-hours) second-minutes))))
   movies
   k))

;; Update the first pair whose predicate holds by deleting its heap root.
(define (update-pairs predicate pairs)
  ;; Walk the list using named let and an accumulator.
  (let loop ((pairs-to-process pairs) (acc '()))
    (cond
      ;; Return unchanged order when no pair matches.
      ((null? pairs-to-process) (reverse acc))
      (else
       ;; Extract current pair components.
       (define current-pair (car pairs-to-process))
       (define current-name (car current-pair))
       (define current-heap (cdr current-pair))
       (cond
         ;; If predicate holds and heap is not empty, update it.
         ((and (predicate current-pair) (not (ph-empty? current-heap)))
          (append (reverse acc)
                  (cons (cons current-name
                              (ph-delete-root merge-max current-heap))
                        (cdr pairs-to-process))))
         ;; Otherwise keep the pair and continue.
         (else
          (loop (cdr pairs-to-process) (cons current-pair acc))))))))

;; Extract best overall ratings across multiple movie heaps.
(define (best-k-ratings-overall pairs k)
  ;; Build a heap of (name . top-rating) pairs.
  (define roots-heap
    (list->ph merge-max-rating
              (map (lambda (pair-from-heap)
                     (let ((movie-name (car pair-from-heap))
                           (movie-heap (cdr pair-from-heap)))
                       (cons movie-name (ph-root movie-heap))))
                   pairs)))
  ;; Extract k best pairs using named let.
  (let loop ((roots-heap-current roots-heap)
             (pairs-current pairs)
             (remaining k)
             (acc '()))
    (cond
      ((or (zero? remaining) (ph-empty? roots-heap-current)) (reverse acc))
      (else
       ;; Extract the current best pair.
       (define best-pair (ph-root roots-heap-current))
       (define best-name (car best-pair))
       (define best-rating (cdr best-pair))
       ;; Find the full heap for this movie.
       (define full-pair (findf (lambda (pair-from-list)
                                  (eq? (car pair-from-list) best-name))
                                pairs-current))
       (define full-heap (cdr full-pair))
       ;; Remove the top rating from the full heap.
       (define updated-full-heap
         (ph-delete-root merge-max full-heap))
       ;; Update the movie heap list with the modified heap.
       (define updated-pairs
         (map (lambda (pair-from-list)
                (if (eq? (car pair-from-list) best-name)
                    (cons best-name updated-full-heap)
                    pair-from-list))
              pairs-current))
       ;; Update the roots heap based on remaining ratings.
       (define updated-roots-heap
         (if (ph-empty? updated-full-heap)
             (ph-delete-root merge-max-rating roots-heap-current)
             (ph-insert merge-max-rating
                        (cons best-name (ph-root updated-full-heap))
                        (ph-delete-root merge-max-rating roots-heap-current))))
       ;; Continue with updated state.
       (let ((remaining-updated (sub1 remaining)))
         (loop updated-roots-heap
               updated-pairs
               remaining-updated
               (cons (cons best-name best-rating) acc)))))))

;; Compute the number of nodes in a pairing heap.
(define (heap-size ph)
  ;; Count this node and all nodes in subheaps.
  (if (null? ph)
      0
      (+ 1 (apply +
                  (map heap-size
                       (cdr ph))))))

;; Add a rating to a movie quad and keep heaps balanced.
(define (add-rating quad rating)
  (let* ((movie-name (car quad))
         (delta (cadr quad))
         (max-heap (caddr quad))
         (min-heap (cadddr quad))
         ;; Decide whether to insert in max-heap.
         (insert-into-max? (or (ph-empty? max-heap)
                               (<= rating (ph-root max-heap))))
         ;; Insert into the chosen heap.
         (max-heap-after (if insert-into-max?
                             (ph-insert merge-max rating max-heap)
                             max-heap))
         (min-heap-after (if insert-into-max?
                             min-heap
                             (ph-insert merge-min rating min-heap)))
         ;; Recompute sizes to update delta.
         (max-size (heap-size max-heap-after))
         (min-size (heap-size min-heap-after))
         (delta-raw (- max-size min-size)))
    ;; Rebalance when needed.
    (cond
      ;; max-heap too large: move its root to min-heap.
      ((> delta-raw 1)
       (let* ((max-root (ph-root max-heap-after))
              (max-heap-trimmed (ph-delete-root merge-max max-heap-after))
              (min-heap-updated (ph-insert merge-min max-root min-heap-after))
              (delta-final (- (heap-size max-heap-trimmed)
                              (heap-size min-heap-updated))))
         (list movie-name delta-final max-heap-trimmed min-heap-updated)))
      ;; min-heap too large: move its root to max-heap.
      ((< delta-raw 0)
       (let* ((min-root (ph-root min-heap-after))
              (min-heap-trimmed (ph-delete-root merge-min min-heap-after))
              (max-heap-updated (ph-insert merge-max min-root max-heap-after))
              (delta-final (- (heap-size max-heap-updated)
                              (heap-size min-heap-trimmed))))
         (list movie-name delta-final max-heap-updated min-heap-trimmed)))
      ;; No rebalance needed.
      (else
       (list movie-name delta-raw max-heap-after min-heap-after)))))

;; Convert a stream of reviews into a stream of quad lists.
(define (reviews->quads reviews)
  (letrec
      ;; Recursive helper to build the output stream.
      ((build-quad-stream
        (lambda (review-stream current-quads)
          (if (stream-empty? review-stream)
              ;; No more reviews.
              empty-stream
              (let* ((current-review (stream-first review-stream))
                     (movie-name (car current-review))
                     (rating (cdr current-review))
                     ;; Find existing quad for this movie.
                     (existing-quad (findf (lambda (quad) (eq? (car quad) movie-name))
                                           current-quads))
                     ;; Update or add the quad for this movie.
                     (next-quads
                      (if existing-quad
                          (map (lambda (quad)
                                 (if (eq? (car quad) movie-name)
                                     (add-rating quad rating)
                                     quad))
                               current-quads)
                          (cons (add-rating (list movie-name 0 empty-ph empty-ph) rating)
                                current-quads))))
                ;; Stream the new state and continue.
                (stream-cons next-quads
                             (build-quad-stream (stream-rest review-stream) next-quads)))))))
    ;; Start with an empty quad list.
    (build-quad-stream reviews '())))

;; Convert a stream of quad lists into a stream of medians.
(define (quads->medians quads)
  ;; Use stream-map to transform each quad list.
  (if (stream-empty? quads)
      empty-stream
      (stream-map
       (lambda (quad-list)
         ;; Map each quad to (name . median).
         (map (lambda (quad)
                (let* ((movie-name (car quad))
                       (delta (cadr quad))
                       (max-heap (caddr quad))
                       (min-heap (cadddr quad))
                       (max-count (heap-size max-heap))
                       (min-count (heap-size min-heap))
                       (total-count (+ max-count min-count)))
                  ;; Choose median based on total parity.
                  (if (odd? total-count)
                      (cons movie-name (ph-root max-heap))
                      (cons movie-name (/ (+ (ph-root max-heap)
                                             (ph-root min-heap))
                                          2)))))
              quad-list))
       quads)))
