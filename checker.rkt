#lang racket

(require "project.rkt")

(define show-defaults 999)
(define prepend #f)
(define nopoints #t)
(define name-ex '(test testcases passed chapter))
(define default-results `(#f 0 () your-code-here))
(define (default-result r) (set! default-results (cons r default-results)))
(define : 'separator)
(define punct 'string)
(define puncte 'string)
(define point 'string)
(define points 'string)
(define BONUS 'string)
(define exercises 'string)
(define total 0)
(define all '())
(define n-ex 0)
(define p-ex 0)
(define n-exercs -1)
(define default-returns '())
(define (ex n sep p . s) (set! n-ex n) (set! p-ex p) (set! all (cons (list n p) all)))
(define exercitiul ex)
(define (sunt n s) (set! n-exercs n))
(define s-a string-append)
(define passed-count 0)
(define total-count 0)
(define (p . L)
  (map (λ (e) (display e) (when (> (string-length (format "~a" e)) 0) (display " "))) L)
  (newline))
(define (p-n-ex)
  (format "[~a]"
          (if nopoints
              (string-join (list (symbol->string (cadddr name-ex)) (number->string n-ex) "/" (number->string n-exercs)))
              n-ex)))
(define (epart ep% pfix full)
  (if (< (caddr ep%) 1)
      (s-a pfix (if full "" (s-a (symbol->string (car name-ex)) " "))
           (if (and nopoints (not full)) "" (number->string n-ex))
           (symbol->string (cadr ep%)))
      (if (and nopoints (not full)) ""
          (s-a pfix (if full "" (s-a (symbol->string (car name-ex)) " "))
               (number->string n-ex)))))

(define (whengood label given expected test-name)
  (let [(pts (* p-ex (caddr label)))]
    (set! passed-count (add1 passed-count))
    (set! total (+ total pts))
    (p test-name "pass")))

(define (whenbad label given expected msg test-name)
  (and (when (member given default-results) (set! default-returns (cons (epart label "" #t) default-returns)))
       (when (or (not (member given default-results)) (<= (length default-returns) show-defaults))
         (bad-res label given expected msg test-name))))

(define (bad-res label given expected msg test-name)
  (p test-name "fail"))

(define (check-conds e gvn conds test-name)
  (or (null? conds)
      (let ([r ((car conds) gvn)])
        (if (eq? r #t)
            (check-conds e gvn (cdr conds) test-name)
            (whenbad e gvn "" (or r "does not satisfy conditions (completeness, stability)") test-name)))))

(define (check-part* part per given main-test expected test-name . conds)
  (let* ([e (list n-ex part per)]
         [p? (pair? (cdr main-test))]
         [p (if p? (car main-test) identity)]
         [t ((if p? cadr car) main-test)]
         [m ((if p? cddr cdr) main-test)]
         [shown-given (p given)])
    (set! total-count (add1 total-count))
    (when (eq? #t (check-conds e given conds test-name))
      (if (t shown-given expected)
          (whengood e shown-given expected test-name)
          (whenbad e shown-given expected m test-name)))))

(define (check given main-test expected . conds)
  (apply check-part* '- 1 given main-test expected 'check conds))

(define the cons)
(define is (cons equal? "differs from expected"))
(define in (cons member "not among expected variants"))
(define same-set-as (cons (λ (x y) (apply equal? (map list->seteqv (list x y)))) "is not the same set as"))
(define same-unique (cons (λ (x y) (and (apply = (map length (list x y))) ((car same-set-as) x y))) "are not the same results as"))

(begin-for-syntax
  (define (extract-test-name datum)
    (cond
      [(and (pair? datum) (eq? (car datum) 'and) (pair? (cdr datum)) (pair? (cddr datum)))
       (extract-test-name (caddr datum))]
      [(and (pair? datum) (eq? (car datum) 'or) (pair? (cdr datum)) (pair? (cddr datum)))
       (extract-test-name (caddr datum))]
      [(and (pair? datum) (eq? (car datum) 'stream-take) (pair? (cdr datum)))
       (extract-test-name (cadr datum))]
      [(pair? datum)
       (let ([head (car datum)])
         (if (symbol? head) head 'value))]
      [(symbol? datum) datum]
      [else 'value])))

(define-syntax (check-part stx)
  (syntax-case stx ()
    [(_ part per given main-test expected conds ...)
     (with-syntax ([name (datum->syntax stx (extract-test-name (syntax->datum #'given)))])
       #'(check-part* part per given main-test expected 'name conds ...))]))

(define m10  (make-movie 'hundreds-of-beavers  10 'comedy    '(1 48) '(slapstick action)))
(define m9   (make-movie '12-angry-men         9  'drama     '(1 36) '(legal)))
(define m8   (make-movie 'manchurian-candidate 8  'thriller  '(2 06) '(spy tragedy)))
(define m7   (make-movie 'm*a*s*h              7  'comedy    '(1 56) '(satire drama)))
(define m6   (make-movie 'pulse-kairo          6  'horror    '(1 59) '(supernatural mystery)))
(define m5   (make-movie 'trap                 5  'horror    '(1 45) '(crime thriller)))
(define ms10 (make-movie 'rear-window          10 'thriller  '(1 52) '(seen drama suspense)))
(define ms9  (make-movie 'm                    9  'thriller  '(1 39) '(seen crime mystery)))
(define ms8  (make-movie 'menilmontant         8  'drama     '(0 38) '(seen tragedy short)))
(define ms7  (make-movie 'neo-tokyo            7  'animation '(0 50) '(seen scifi fantasy)))
(define ms3  (make-movie 'maniac               3  'horror    '(0 51) '(seen b-horror)))

(define just-conds (cons (lambda (_ __) #t) "this shouldn't happen?..."))

(define (ph->list ph)
  (if (ph-empty? ph) '()
      (apply append (list (ph-root ph)) (map ph->list (ph-subtrees ph)))))

(define inf-stream
  (stream-cons '(a . 7)
               (stream-cons '(b . 8)
                            (stream-cons '(b . 9) inf-stream))))

(define (stream-equals? ref)
  (lambda (candidate)
    (if (not (stream? candidate))
        "not a stream, as required"
        (let ([candidate-list (stream->list candidate)])
          (or (equal? candidate-list ref)
              (format "has different elements than required: ~s ~s" candidate-list ref))))))

(define (same-seq-of-sets ref)
  (lambda (candidate)
    (if (not (stream? candidate))
        "not a stream, as required"
        (let* ([candidate-list (stream->list candidate)]
               [len-candidate  (length candidate-list)]
               [len-ref        (length ref)])
          (if (not (= len-candidate len-ref))
              (format "has the wrong number of elements: has ~s, expected ~s" len-candidate len-ref)
              (let iter ([cc candidate-list] [rr ref] [i 1])
                (cond
                  [(null? cc) true]
                  [(equal? (list->set (car cc)) (list->set (car rr)))
                   (iter (cdr cc) (cdr rr) (add1 i))]
                  [else (format "wrong elements at step ~s: got ~s expected ~s" i (car cc) (car rr))])))))))

(define (has-right-type? res)
  (define (elem-has-right-type? x) (and (pair? x) (symbol? (car x)) (number? (cdr x))))
  (if (and (list? res) (andmap elem-has-right-type? res))
      true
      "does not have the required type (list of Symbol x Number pairs)"))

(define (valid-counts? ref-pairs)
  (define (make-multiset l)
    (foldl (lambda (x mset) (hash-set mset x (add1 (hash-ref mset x 0))))
           (make-immutable-hash)
           l))
  (define (superset? superms ms)
    (andmap identity (hash-map ms (lambda (k v) (<= v (hash-ref superms k 0))))))
  (define (tagged-pairs symbol-ph)
    (match symbol-ph
      [(cons symbol ph) (map (lambda (i) (cons symbol i)) (ph->list ph))]))
  (define ref-counts (make-multiset (apply append (map tagged-pairs ref-pairs))))
  (lambda (candidate-pairs)
    (if (superset? ref-counts (make-multiset candidate-pairs))
        true
        "not a subset of initial elements; maybe duplicated or wrong names?")))

(define (valid-order? ref-pairs k)
  (define all-ratings      (apply append (map (lambda (p) (ph->list (cdr p))) ref-pairs)))
  (define sorted-ratings   (sort all-ratings >))
  (define expected-ratings (take sorted-ratings (min k (length sorted-ratings))))
  (lambda (candidate-pairs)
    (if (equal? expected-ratings (map cdr candidate-pairs))
        true
        (format "seems to have wrong ratings (expected ~s in this order)" expected-ratings))))

(check-part 'a (/ 1 10) (null? empty-ph) is #t)
(check-part 'b (/ 1 10) (and (procedure? value->ph) (value->ph 3)) is '(3))
(check-part 'c (/ 1 10) (and (procedure? ph-empty?) (ph-empty? empty-ph)) is #t)
(check-part 'd (/ 1 10) (or (not (procedure? ph-empty?)) (ph-empty? '(3))) is #f)
(check-part 'e (/ 1 10) (and (procedure? value->ph) (ph-root (value->ph 5))) is 5)
(check-part 'f (/ 1 10) (ph-root '(3 (2) (1 (0)))) is 3)
(check-part 'g (/ 1 10) (ph-root empty-ph) is #f)
(check-part 'h (/ 1 10) (ph-subtrees '(3 (2) (1 (0)))) is '((2) (1 (0))))
(check-part 'i (/ 1 10) (and (procedure? value->ph) (ph-subtrees (value->ph 4))) is '())
(check-part 'j (/ 1 10) (ph-subtrees empty-ph) is #f)

(check-part 'a (/ 1 15) (merge-heaps '() '()) is '())
(check-part 'b (/ 1 15) (merge-heaps '() '(4)) is '(4))
(check-part 'c (/ 1 15) (merge-heaps '(7 (1)) '()) is '(7 (1)))
(check-part 'd (/ 1 5) (merge-heaps '(7 (1) (3)) '(4)) is '(7 (4) (1) (3)))
(check-part 'e (/ 1 5) (merge-heaps '(8 (5 (4)) 7) '(9 (3) (6))) is '(9 (8 (5 (4)) 7) (3) (6)))
(check-part 'f (/ 1 5) (merge-heaps '(5 (1)) '(5 (4) (4))) is '(5 (5 (4) (4)) (1)))
(check-part 'g (/ 1 5) (merge-heaps '(5 (4) (4)) '(5 (1))) is '(5 (5 (1)) (4) (4)))

(check-part 'a (/ 1 10) (ph-insert merge-max 2 '()) is '(2))
(check-part 'b (/ 1 10) (ph-insert merge-max 1 '(4)) is '(4 (1)))
(check-part 'c (/ 1 5) (ph-insert merge-max 8 '(5 (2))) is '(8 (5 (2))))
(check-part 'd (/ 1 5) (ph-insert merge-max 7 '(9 (2) (4) (8))) is '(9 (7) (2) (4) (8)))
(check-part 'e (/ 1 5) (ph-insert merge-max 10 '(5 (4 (2)) (3))) is '(10 (5 (4 (2)) (3))))
(check-part 'f (/ 1 5) (ph-insert merge-max 9 '(9 (7) (3))) is '(9 (9) (7) (3)))

(check-part 'a (/ 1 10) (list->ph merge-max '()) is '())
(check-part 'b (/ 1 10) (list->ph merge-max '(7)) is '(7))
(check-part 'd (/ 1 5) (list->ph merge-max '(7 6 5 4 3 2 1)) is '(7 (6 (5 (4 (3 (2 (1))))))))
(check-part 'e (/ 1 5) (list->ph merge-max '(1 2 3 4 5 6 7)) is '(7 (1) (2) (3) (4) (5) (6)))
(check-part 'f (/ 1 5) (list->ph merge-max '(9 6 10 7 8 5 2 4 3 1)) is '(10 (9) (6) (8 (7) (5 (4 (2) (3 (1)))))))
(check-part 'g (/ 1 5) (list->ph merge-max '(9 5 11 3 8 5 2 5 3 1)) is '(11 (9) (5) (8 (3) (5 (5) (2) (3 (1))))))

(check-part 'a (/ 1 15) (two-pass-merge-left-right merge-max '()) is '())
(check-part 'b (/ 1 15) (two-pass-merge-left-right merge-max '((5 (4)))) is '(5 (4)))
(check-part 'c (/ 1 15) (two-pass-merge-left-right merge-max '((8 (3)) (7 (2)))) is '(8 (7 (2)) (3)))
(check-part 'd (/ 1 15) (two-pass-merge-left-right merge-max '((2) (8) (4 (1)) (9))) is '(9 (8 (2)) (4 (1))))
(check-part 'e (/ 1 15) (two-pass-merge-left-right merge-max '((4 (3))
                                                             (10 (6) (6 (5)))
                                                             (8 (2))))
            is '(10 (8 (2)) (4 (3)) (6) (6 (5))))
(check-part 'f (/ 1 15) (two-pass-merge-left-right merge-max '((6 (2))
                                                             ()
                                                             (4 (4 (1)))
                                                             (8 (3 (2) (3)))
                                                             (9)))
            is '(9 (8 (6 (2)) (4 (4 (1))) (3 (2) (3)))))
(check-part 'g (/ 1 15) (two-pass-merge-left-right merge-max '((15 (7) (12))
                                                             (8)
                                                             (11 (7))
                                                             (13 (8) (3) (2))
                                                             (11 (2) (6) (10) (7))
                                                             (9 (0))))
            is '(15 (11 (9 (0)) (2) (6) (10) (7)) (13 (11 (7)) (8) (3) (2)) (8) (7) (12)))
(check-part 'h (/ 1 15) (two-pass-merge-left-right merge-max '((79 (61) (11)) (42 (37)) (74 (9) (69 (5)))
                                                            (19) (65 (20) (37)) (77)
                                                            (98 (64 (27) (48))) (91) (0)))
            is '(98 (0) (79 (77 (65 (20) (37))) (74 (19) (9) (69 (5))) (42 (37)) (61) (11)) (91) (64 (27) (48))))
(check-part 'i (/ 1 15) (two-pass-merge-left-right merge-max '((60) (86 (80) (20)) (46 (1)) (58) (73 (53 (0)))
                                                              (85) (38) (73 (34) (22)) (58 (24)) (53)
                                                              (87 (16)) (91 (35) (11)) (93 (49 (18))) (48)
                                                              (73 (49))))
            is '(93 (73 (49)) (91 (86 (58 (53) (24)) (73 (38) (34) (22)) (85 (73 (53 (0))))
                                      (58 (46 (1))) (60) (80) (20)) (87 (16)) (35) (11)) (48) (49 (18))))
(check-part 'j (/ 1 15) (two-pass-merge-left-right merge-max '((84 (3)) (87) (5) (92 (21 (12))) (53 (43 (3))) (54 (35))
                                                      (51 (33) (36)) (24 (12) (6)) (75 (7)) (36)
                                                      (75 (49 (20))) (63) (40) (31) (83 (16)) (85 (26) (24))
                                                      (23) (15) (44 (40 (35))) (89)))
            is '(92 (89 (44 (40 (35)))) (23 (15)) (85 (83 (16)) (26) (24)) (40 (31)) (75 (63) (49 (20)))
                    (75 (36) (7)) (51 (24 (12) (6)) (33) (36)) (54 (53 (43 (3))) (35)) (87 (84 (3))) (5)
                    (21 (12))))
(check-part 'k (/ 1 15) (two-pass-merge-left-right merge-max '((6) (8 (0)) (8))) is '(8 (8) (6) (0)))
(check-part 'l (/ 1 15) (two-pass-merge-left-right merge-max '((10 (9) (5)) () (10 (6)) (5 (1)))) is '(10 (10 (5 (1)) (6)) (9) (5)))
(check-part 'm (/ 1 15) (two-pass-merge-left-right merge-max '((37) (47 (32)) (33) (22 (21)) (42 (26) (30)) (47 (27) (46 (38)))))
            is '(47 (47 (42 (26) (30)) (27) (46 (38))) (33 (22 (21))) (37) (32)))
(check-part 'n (/ 1 15) (two-pass-merge-left-right merge-max '((26) (30 (25) (24) (12)) (22) (25 (1)) (20 (18) (17) (3))
                                                              (29 (17)) (30 (21)) (28 (8))))
            is '(30 (30 (28 (8)) (21)) (29 (20 (18) (17) (3)) (17)) (25 (22) (1)) (26) (25) (24) (12)))
(check-part 'o (/ 1 15) (two-pass-merge-left-right merge-max '((22 (11) (8) (0) (21)) (39 (35)) (9 (4)) (22 (6) (1) (14)) (23 (1))
                                                            (39 (2) (13)) (24 (1) (15) (23)) (32 (12) (5))
                                                            (36) (25 (19) (11)) (34)))
            is '(39 (34) (36 (25 (19) (11))) (32 (24 (1) (15) (23)) (12) (5))
                    (39 (23 (1)) (2) (13)) (22 (9 (4)) (6) (1) (14)) (22 (11) (8) (0) (21)) (35)))

(check-part 'a (/ 1 15) (two-pass-merge-right-left '()) is '())
(check-part 'b (/ 1 15) (two-pass-merge-right-left '((5 (4)))) is '(5 (4)))
(check-part 'c (/ 1 15) (two-pass-merge-right-left '((8 (3)) (7 (2)))) is '(8 (7 (2)) (3)))
(check-part 'd (/ 1 15) (two-pass-merge-right-left '((2) (8) (4 (1)) (9))) is '(9 (8 (2)) (4 (1))))
(check-part 'e (/ 1 15) (two-pass-merge-right-left '((4 (3))
                                             (10 (6) (6 (5)))
                                             (8 (2))))
            is '(10 (4 (3)) (8 (2)) (6) (6 (5))))
(check-part 'f (/ 1 15) (two-pass-merge-right-left '((6 (2))
                                             ()
                                             (4 (4 (1)))
                                             (8 (3 (2) (3)))
                                             (9)))
            is '(9 (6 (2)) (4 (4 (1))) (8 (3 (2) (3)))))
(check-part 'g (/ 1 15) (two-pass-merge-right-left '((15 (7) (12))
                                             (8)
                                             (11 (7))
                                             (13 (8) (3) (2))
                                             (11 (2) (6) (10) (7))
                                             (9 (0))))
            is '(15 (13 (11 (9 (0)) (2) (6) (10) (7)) (11 (7)) (8) (3) (2)) (8) (7) (12)))
(check-part 'h (/ 1 15) (two-pass-merge-right-left '((43) (94) (65 (63 (43))) (27) (39) (92 (61))
                                                  (81 (23) (80)) (64) (99) (95 (87)) (94 (94 (27)))))
            is '(99 (43) (94 (65 (63 (43)))) (39 (27)) (92 (81 (23) (80)) (61))
                    (95 (94 (94 (27))) (87)) (64)))
(check-part 'i (/ 1 15) (two-pass-merge-right-left '((75 (61) (70) (50)) (73) (86 (15) (84)) (97 (0) (73) (58))
                                                                 (99) (81 (51) (17)) (97 (95) (83) (56))
                                                                 (61 (24 (7))) (94 (41)) (32 (30) (21) (6))
                                                                 (16) (14) (99 (60) (7)) (55 (49) (19) (42)) (0) (75)))
            is '(99 (75 (73) (61) (70) (50)) (97 (86 (15) (84)) (0) (73) (58)) (99 (81 (51) (17)))
                    (97 (61 (24 (7))) (95) (83) (56)) (94 (32 (30) (21) (6)) (41)) (16 (14)) (75 (0))
                    (55 (49) (19) (42)) (60) (7)))
(check-part 'j (/ 1 15) (two-pass-merge-right-left
                         '((69) (29) (86 (37)) (67) (33 (7)) (51 (48)) (75) (76 (63)) (23) (96 (89))
                                (14 (3)) (94) (86) (39 (35)) (68) (39 (17)) (16 (4)) (82 (0)) (52) (24 (13))))
            is '(96 (69 (29)) (86 (67) (37)) (51 (33 (7)) (48)) (76 (75) (63))
                    (94 (86 (82 (68 (39 (17))) (52 (24 (13))) (16 (4)) (0)) (39 (35))) (14 (3))) (23) (89)))
(check-part 'k (/ 1 15) (two-pass-merge-right-left '((8) (8 (4)) (2))) is '(8 (8) (2) (4)))
(check-part 'l (/ 1 15) (two-pass-merge-right-left '((6 (5 (1))) (8 (7)) () (8 (4)))) is '(8 (8 (6 (5 (1))) (7)) (4)))
(check-part 'm (/ 1 15) (two-pass-merge-right-left '((11 (4)) (4) (13 (2) (1) (7)) (9) (9 (5) (8)) (13)))
            is '(13 (11 (4) (4)) (13 (9) (2) (1) (7)) (9 (5) (8))))
(check-part 'n (/ 1 15) (two-pass-merge-right-left '((36 (9) (27) (27) (3)) (37) (7 (1)) (35 (7) (26) (4 (4))) (34 (14))
                                                                    (37 (33) (37) (9)) (26 (1) (18) (25))))
            is '(37 (36 (9) (27) (27) (3)) (37 (7 (1))) (35 (34 (14)) (7) (26) (4 (4)))
                    (26 (1) (18) (25)) (33) (37) (9)))
(check-part 'o (/ 1 15) (two-pass-merge-right-left '((37 (27 (14) (4))) (40) (25 (15)) (12) (35 (14) (22) (3)) (1)
                                                                (37 (32 (26) (31) (31))) (38 (34) (33) (18) (21))
                                                                (38 (34 (8 (7) (3)))) (23 (21)) (15) (28 (24) (22))))
            is '(40 (38 (25 (12) (15)) (35 (1) (14) (22) (3))
                        (38 (37 (32 (26) (31) (31))) (34) (33) (18) (21)) (28 (15) (24) (22))
                        (23 (21)) (34 (8 (7) (3)))) (37 (27 (14) (4)))))

(check-part 'a (/ 1 10) (tournament-merge '()) is '())
(check-part 'b (/ 1 10) (tournament-merge '((3 (2) (1)))) is '(3 (2) (1)))
(check-part 'c (/ 1 10) (tournament-merge '((4) (5 (3) (2)))) is '(5 (4) (3) (2)))
(check-part 'd (/ 1 10) (tournament-merge '((87)
                                            (31 (10))
                                            (83 (11))
                                            (86 (12))
                                            ()
                                            (92)
                                            (66)))
            is '(92 (87 (86 (83 (11)) (12)) (31 (10))) (66)))
(check-part 'e (/ 1 10) (tournament-merge '((50) (61 (41) (14)) (64) (54) (32)
                                                 (4) (86 (26)) (37 (34 (23)))))
            is '(86 (64 (61 (50) (41) (14)) (54)) (32 (4)) (37 (34 (23))) (26)))
(check-part 'f (/ 1 10) (tournament-merge '((3 (2))
                                            (6)
                                            (16)
                                            (14 (9))
                                            (6)
                                            (20)
                                            (15 (1) (7))))
            is '(20 (16 (6 (3 (2))) (14 (9))) (15 (1) (7)) (6)))
(check-part 'g (/ 1 10) (tournament-merge '((28 (12))
                                            (21)
                                            (33)
                                            (40 (38))
                                            (9 (9))
                                            (15)
                                            (39 (23))
                                            (30 (29) (22))))
            is '(40 (39 (15 (9 (9))) (30 (29) (22)) (23)) (28 (21) (12)) (33) (38)))
(check-part 'h (/ 1 10) (tournament-merge '((37)
                                            (70 (21) (65))
                                            (63 (39) (10) (40))
                                            (25 (24) (22))
                                            (95 (93))
                                            (31 (23))
                                            (82 (68) (37))))
            is '(95 (70 (63 (25 (24) (22)) (39) (10) (40)) (37) (21) (65)) (82 (68) (37)) (31 (23)) (93)))
(check-part 'i (/ 1 10) (tournament-merge '((0)
                                            (64 (28) (2) (38))
                                            (71 (61 (32)))
                                            (87 (28) (13))
                                            (96 (72 (17) (26)))
                                            (10)
                                            (67 (6))
                                            (89 (80))
                                            (9)
                                            (28 (1) (0))))
            is '(96 (28 (9) (1) (0)) (87 (64 (0) (28) (2) (38)) (71 (61 (32))) (28) (13)) (89 (67 (6)) (80)) (10) (72 (17) (26))))
(check-part 'j (/ 1 10) (tournament-merge '((91 (43)) (55 (14)) (50) (68) (59) (80 (1))
                                                      (44 (38)) (30) (17) (77 (4)) (80 (66)) (84)
                                                      (67 (1)) (77 (22)) (99 (55)) (35) (49) (47 (47))))
            is '(99 (49 (47 (47))) (91 (80 (44 (30) (38)) (59) (1)) (68 (50)) (55 (14)) (43)) (84 (77 (17) (4)) (80 (66))) (77 (67 (1)) (22)) (35) (55)))

(check-part 'a (/ 1 5) (ph-delete-root merge-max '()) is #f)
(check-part 'b (/ 1 5) (ph-delete-root merge-max '(3)) is '())
(check-part 'c (/ 1 5) (ph-delete-root merge-max '(3 (2) (1))) is '(2 (1)))
(check-part 'd (/ 1 5) (ph-delete-root merge-max '(70 (4 (3)) (10 (6) (6 (5))) (8 (2)))) is '(10 (8 (2)) (4 (3)) (6) (6 (5))))
(check-part 'e (/ 1 5) (ph-delete-root merge-max '(80 (15 (7) (12))
                                         (8)
                                         (11 (7))
                                         (13 (8) (3) (2))
                                         (11 (2) (6) (10) (7))
                                         (9 (0))))
            is '(15 (11 (9 (0)) (2) (6) (10) (7)) (13 (11 (7)) (8) (3) (2)) (8) (7) (12)))

(when (andmap procedure? (list merge-max merge-min merge-max-rating))
(check-part 'a (/ 1 10) (merge-max '() '(3)) is '(3))
(check-part 'b (/ 1 10) (merge-max '(7 (2)) '()) is '(7 (2)))
(check-part 'c (/ 1 10) (merge-max '(7 (2)) '(9)) is '(9 (7 (2))))
(check-part 'd (/ 1 10) (merge-max '(5 (2)) '(3 (1))) is '(5 (3 (1)) (2)))
(check-part 'e (/ 1 10) (merge-max '(5 (1)) '(5 (4) (4))) is '(5 (5 (4) (4)) (1)))
(check-part 'f (/ 1 10) (merge-min '(2 (7)) '(9)) is '(2 (9) (7)))
(check-part 'g (/ 1 10) (merge-min '(2 (5)) '(1 (3))) is '(1 (2 (5)) (3)))
(check-part 'h (/ 1 10) (merge-min '(4 (5) (5)) '(4 (6))) is '(4 (4 (6)) (5) (5)))
(check-part 'i (/ 1 10) (merge-max-rating (list '(manchurian-candidate . 8) (list '(neo-tokyo . 7)))
                                          (list '(12-angry-men . 9)))
            is (list '(12-angry-men . 9)
                     (list '(manchurian-candidate . 8)
                           (list '(neo-tokyo . 7)))))
(check-part 'j (/ 1 10) (merge-max-rating (list '(menilmontant . 8) (list '(m*a*s*h . 7)))
                                          (list '(manchurian-candidate . 8)))
            is (list '(menilmontant . 8)
                     (list '(manchurian-candidate . 8))
                     (list '(m*a*s*h . 7)))))

(check-part 'a (/ 1 1) (list->movie '(12-angry-men 9 drama (1 36) (legal))) is m9)

(check-part 'a (/ 1 1)
            (mark-as-seen (make-movie '12-angry-men 9 'drama '(1 36) '(legal)))
            is            (make-movie '12-angry-men 9 'drama '(1 36) '(seen legal)))

(check-part 'a (/ 1 2)
            (mark-as-seen-from-list
             (list
              (make-movie '12-angry-men         9  'drama    '(1 36) '(legal))
              ms10
              (make-movie 'manchurian-candidate 8  'thriller '(2 06) '(spy tragedy))
              m6
              (make-movie 'm*a*s*h              7  'comedy   '(1 56) '(satire drama)))
             '(manchurian-candidate m*a*s*h 12-angry-men)
             )
            is
            (list
             (make-movie '12-angry-men         9  'drama    '(1 36) '(seen legal))
             ms10
             (make-movie 'manchurian-candidate 8  'thriller '(2 06) '(seen spy tragedy))
             m6
             (make-movie 'm*a*s*h              7  'comedy   '(1 56) '(seen satire drama))))
(check-part 'b (/ 1 2)
            (mark-as-seen-from-list
             (list
              ms3
              m5
              m6
              (make-movie 'the-lives-of-others 10  'drama    '(2 17) '(german)))
             '(the-kite-runner the-lives-of-others rush ford-v-ferrari)
             )
            is
            (list
             ms3
             m5
             m6
             (make-movie 'the-lives-of-others 10  'drama    '(2 17) '(seen german))))

(check-part 'a (/ 1 2) (extract-seen (list (make-movie 'the-green-mile 9 'drama '(3 9) '(supernatural seen))
                                           m8 ms8 m10 ms10 ms9)) is '(the-green-mile menilmontant rear-window m))
(check-part 'b (/ 1 2) (extract-seen (list m8 m10 m9 m7))        is '())

(check-part 'a (/ 1 3) (rating-stats '()) is '(0 . 0))
(check-part 'b (/ 1 3) (rating-stats (list m9 ms10 m7 ms3)) is '(13/2 . 8))
(check-part 'c (/ 1 3) (rating-stats (list m9 m7 m10 m8 m5)) is '(0 . 39/5))

(check-part 'a (/ 1 1) (extract-name-rating (list ms8 m7 m8 ms3))
            is '((menilmontant . 8) (m*a*s*h . 7) (manchurian-candidate . 8) (maniac . 3)))

(check-part 'a (/ 1 5) (make-rating-ph '()) is '())
(check-part 'b (/ 1 5) (make-rating-ph (list m9)) is (list '(12-angry-men . 9)))
(check-part 'c (/ 1 5) (make-rating-ph (list m7 m5 m10))
            is (list '(hundreds-of-beavers . 10) (list '(m*a*s*h . 7)) (list '(trap . 5))))
(check-part 'd (/ 1 5) (make-rating-ph (list ms8 m10 m9 ms9))
            is (list '(hundreds-of-beavers . 10) (list '(menilmontant . 8)) (list '(m . 9) (list '(12-angry-men . 9)))))
(check-part 'e (/ 1 5) (make-rating-ph (list ms10 m6 ms8 m8 m7 ms3))
            is (list '(rear-window . 10)
                     (list '(manchurian-candidate . 8)
                           (list '(pulse-kairo . 6))
                           (list '(menilmontant . 8))
                           (list '(m*a*s*h . 7)
                                 (list '(maniac . 3))))))

(when (andmap procedure? (list best-k-rating best-k-duration))
(check-part 'a (/ 1 10) (best-k-rating '() 0) is '())
(check-part 'b (/ 1 10) (best-k-rating (list m8 ms9 ms3 m7) 4) is (list ms9 m8 m7 ms3))
(check-part 'c (/ 1 10) (best-k-rating (list m6 m5 m7) 10) is (list m7 m6 m5))
(check-part 'd (/ 1 10) (best-k-rating (list m6 m10 m5 m7 m9 ms3) 3) is (list m10 m9 m7))
(check-part 'e (/ 1 10) (best-k-rating (list m8 m7 ms8) 3) in (list (list m8 ms8 m7) (list ms8 m8 m7)))
(check-part 'f (/ 1 10) (best-k-duration (list ms7) 0) is '())
(check-part 'g (/ 1 10) (best-k-duration (list m8 ms9 ms3 m7) 4) is (list ms3 ms9 m7 m8))
(check-part 'h (/ 1 10) (best-k-duration (list m6 m5 m7) 10) is (list m5 m7 m6))
(check-part 'i (/ 1 10) (best-k-duration (list m6 m10 m5 m7 m9 ms3) 3) is (list ms3 m9 m5))
(check-part 'f (/ 1 10) (best-k-duration (list m8 ms10 m8) 3) is (list ms10 m8 m8)))

(check-part 'a (/ 1 5)
            (update-pairs (lambda (_) true)
                          '((a 10 (9) (10 (8) (9 (7) (9 (8)))))
                            (b 10 (9) (6) (8) (9) (8) (7 (7)))
                            (c 10 (8) (10 (8) (7) (9) (8) (6)))))
            is '((a 10 (9) (8) (9 (7) (9 (8))))
                 (b 10 (9) (6) (8) (9) (8) (7 (7)))
                 (c 10 (8) (10 (8) (7) (9) (8) (6)))))
(check-part 'b (/ 1 5)
            (update-pairs (lambda (p) (equal? (ph-root (cdr p)) 10))
                          '((a 9.5 (9) (9.5 (8) (9 (7) (9 (8)))))
                            (b 9.5 (9) (6) (8) (9) (8) (7 (7)))
                            (c)
                            (d 10 (8) (9.5 (8) (7) (9) (8) (6)))))
            is '((a 9.5 (9) (9.5 (8) (9 (7) (9 (8)))))
                 (b 9.5 (9) (6) (8) (9) (8) (7 (7)))
                 (c)
                 (d 9.5 (8) (8) (7) (9) (8) (6))))
(check-part 'c (/ 1 5)
            (update-pairs (lambda (p) (equal? 'b (car p)))
                          '((a 10 (9) (10 (8) (9 (7) (9 (8)))))
                            (b 10 (9) (6) (8) (9) (8) (7 (7)))
                            (c 10 (8) (10 (8) (7) (9) (8) (6)))))
            is '((a 10 (9) (10 (8) (9 (7) (9 (8)))))
                 (b 9 (8 (7 (7))) (9 (8)) (6))
                 (c 10 (8) (10 (8) (7) (9) (8) (6)))))
(let ([pairs '((a 3 (2) (1))
               (b 10 (7 (3)) 5)
               (c)
               (d 2)
               (e))])
  (check-part 'd (/ 1 5) (update-pairs (lambda (_) false) pairs) is pairs)
  (check-part 'e (/ 1 5) (update-pairs (lambda (p) (ph-empty? (cdr p))) pairs) is pairs))

(let ([pairs '() ])
  (check-part 'a (/ 1 10) (best-k-ratings-overall pairs 7) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 7)))
(let ([pairs '((A 9 (7) (8))
               (B 10))])
  (check-part 'b (/ 1 10) (best-k-ratings-overall pairs 1) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 1))
  (check-part 'c (/ 1 10) (best-k-ratings-overall pairs 3) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 3))
  (check-part 'd (/ 1 10) (best-k-ratings-overall pairs 4) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 4)))
(let ([pairs '((a 10 (9) (10 (8) (9 (7) (9 (8)))))
               (b 10 (9) (6) (8) (9) (8) (7 (7)))
               (c 10 (8) (10 (8) (7) (9) (8) (6))))])
  (check-part 'e (/ 1 10) (best-k-ratings-overall pairs 3) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 3))
  (check-part 'f (/ 1 10) (best-k-ratings-overall pairs 7) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 7))
  (check-part 'g (/ 1 10) (best-k-ratings-overall pairs 12) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 12))
  (check-part 'h (/ 1 10) (best-k-ratings-overall pairs 24) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 24))
  (check-part 'i (/ 1 10) (best-k-ratings-overall pairs 0) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 0))
  (check-part 'j (/ 1 10) (best-k-ratings-overall pairs 300) just-conds 'nil has-right-type? (valid-counts? pairs) (valid-order? pairs 300)))

(check-part 'a (/ 1 15) (add-rating '(a 0 (7) (7))  7)   is '(a 1 (7 (7)) (7)))
(check-part 'b (/ 1 15) (add-rating '(a 1 (4) ()) 7)   is '(a 0 (4) (7)))
(check-part 'c (/ 1 15) (add-rating '(a 1 (7) ()) 4)   is '(a 0 (4) (7)))
(check-part 'd (/ 1 15) (add-rating '(a 0 (4) (7)) 5)  is '(a 1 (5 (4)) (7)))
(check-part 'e (/ 1 15) (add-rating '(a 0 (4) (7)) 10) is '(a 1 (7 (4)) (10)))
(check-part 'f (/ 1 15) (add-rating '(a 0 (4) (7)) 1)  is '(a 1 (4 (1)) (7)))
(check-part 'g (/ 1 15) (add-rating '(dontgiveup 1 (2 (1)) (8)) 1) is '(dontgiveup 0 (1 (1)) (2 (8))))
(check-part 'h (/ 1 15) (add-rating '(boss 1 (7 (7) (2)) (8 (10))) 5) is '(boss 0 (7 (2) (5)) (7 (8 (10)))))
(check-part 'i (/ 1 15) (add-rating '(youcandoit 1 (3 (1) (2)) (4 (7))) 5) is '(youcandoit 0 (3 (1) (2)) (4 (5) (7))))
(check-part 'j (/ 1 15) (add-rating '(dontgiveup 1 (7 (4) (6 (2))) (10 (10 (10)))) 9) is '(dontgiveup 0 (7 (4) (6 (2))) (9 (10 (10 (10))))))
(check-part 'k (/ 1 15) (add-rating '(omg 0 (6 (2) (5 (2))) (8 (8 (10) (9)))) 3) is '(omg 1 (6 (3) (2) (5 (2))) (8 (8 (10) (9)))))
(check-part 'l (/ 1 15) (add-rating '(youcandoit 0 (4 (2) (4) (1)) (4 (5 (7) (10)))) 4) is '(youcandoit 1 (4 (4) (2) (4) (1)) (4 (5 (7) (10)))))
(check-part 'm (/ 1 15) (add-rating '(omg 0 (5 (2) (2) (3)) (5 (6) (6 (6)))) 1) is '(omg 1 (5 (1) (2) (2) (3)) (5 (6) (6 (6)))))
(check-part 'n (/ 1 15) (add-rating '(boss 1 (5 (5) (1) (2) (4)) (8 (9) (9) (10))) 6) is '(boss 0 (5 (5) (1) (2) (4)) (6 (8 (9) (9) (10)))))
(check-part 'o (/ 1 15) (add-rating '(dontgiveup 0 (5 (3 (1) (2) (2))) (5 (9) (9) (5 (7)))) 5) is '(dontgiveup 1 (5 (5) (3 (1) (2) (2))) (5 (9) (9) (5 (7)))))

(check-part 'a (/ 1 9) (reviews->quads empty-stream) is empty-stream)
(check-part 'b (/ 1 9) (stream-take (reviews->quads inf-stream) 5)
            just-conds 'nil (same-seq-of-sets '([(a 1 (7) ())]
                                                [(b 1 (8) ()) (a 1 (7) ())]
                                                [(b 0 (8) (9)) (a 1 (7) ())]
                                                [(b 0 (8) (9)) (a 0 (7) (7))]
                                                [(b 1 (8 (8)) (9)) (a 0 (7) (7))])))
(check-part 'c (/ 1 9) (reviews->quads (stream '(a . 4) '(a . 1))) just-conds 'nil (stream-equals? '([(a 1 (4) ())]
                                                                                                     [(a 0 (1) (4))])))
(check-part 'd (/ 1 9) (reviews->quads (stream '(a . 4) '(b . 1)))
            just-conds 'nil (same-seq-of-sets '([(a 1 (4) ())]
                                                [(a 1 (4) ()) (b 1 (1) ())])))
(check-part 'e (/ 1 9) (reviews->quads (stream '(a . 4) '(b . 1) '(a . 2)))
            just-conds 'nil (same-seq-of-sets '([(a 1 (4) ())]
                                                [(a 1 (4) ()) (b 1 (1) ())]
                                                [(a 0 (2) (4)) (b 1 (1) ())])))
(check-part 'f (/ 1 9) (reviews->quads (stream '(a . 4) '(b . 1) '(a . 2) '(c . 7) '(b . 3) '(c . 9)))
            just-conds 'nil (same-seq-of-sets '([(a 1 (4) ())]
                                                [(a 1 (4) ()) (b 1 (1) ())]
                                                [(a 0 (2) (4)) (b 1 (1) ())]
                                                [(a 0 (2) (4)) (b 1 (1) ()) (c 1 (7) ())]
                                                [(a 0 (2) (4)) (b 0 (1) (3)) (c 1 (7) ())]
                                                [(a 0 (2) (4)) (b 0 (1) (3)) (c 0 (7) (9))])))
(check-part 'g (/ 1 9) (reviews->quads (stream '(c . 6) '(c . 1) '(a . 3) '(b . 2) '(a . 1) '(a . 1) '(a . 2)))
            just-conds 'nil (same-seq-of-sets '([(c 1 (6) ())]
                                                [(c 0 (1) (6))]
                                                [(c 0 (1) (6)) (a 1 (3) ())]
                                                [(c 0 (1) (6)) (a 1 (3) ()) (b 1 (2) ())]
                                                [(c 0 (1) (6)) (a 0 (1) (3)) (b 1 (2) ())]
                                                [(c 0 (1) (6)) (a 1 (1 (1)) (3)) (b 1 (2) ())]
                                                [(c 0 (1) (6)) (a 0 (1 (1)) (2 (3))) (b 1 (2) ())])))
(check-part 'h (/ 1 9) (reviews->quads (stream '(d . 2) '(c . 9) '(d . 7) '(f . 4) '(b . 4) '(c . 6) '(d . 3) '(e . 2) '(e . 6) '(a . 3) '(f . 1)))
            just-conds 'nil (same-seq-of-sets '([(d 1 (2) ())]
                                                [(d 1 (2) ()) (c 1 (9) ())]
                                                [(d 0 (2) (7)) (c 1 (9) ())]
                                                [(d 0 (2) (7)) (c 1 (9) ()) (f 1 (4) ())]
                                                [(d 0 (2) (7)) (c 1 (9) ()) (f 1 (4) ()) (b 1 (4) ())]
                                                [(d 0 (2) (7)) (c 0 (6) (9)) (f 1 (4) ()) (b 1 (4) ())]
                                                [(d 1 (3 (2)) (7)) (c 0 (6) (9)) (f 1 (4) ()) (b 1 (4) ())]
                                                [(d 1 (3 (2)) (7)) (c 0 (6) (9)) (f 1 (4) ()) (b 1 (4) ()) (e 1 (2) ())]
                                                [(d 1 (3 (2)) (7)) (c 0 (6) (9)) (f 1 (4) ()) (b 1 (4) ()) (e 0 (2) (6))]
                                                [(d 1 (3 (2)) (7)) (c 0 (6) (9)) (f 1 (4) ()) (b 1 (4) ()) (e 0 (2) (6)) (a 1 (3) ())]
                                                [(d 1 (3 (2)) (7)) (c 0 (6) (9)) (f 0 (1) (4)) (b 1 (4) ()) (e 0 (2) (6)) (a 1 (3) ())])))
(check-part 'i (/ 1 9) (reviews->quads (stream '(b . 8) '(g . 4) '(h . 8) '(g . 4) '(d . 7) '(a . 4) '(g . 8) '(g . 6) '(c . 6) '(f . 3) '(d . 2) '(e . 5) '(a . 6) '(b . 4) '(f . 6) '(b . 3) '(d . 5)))
            just-conds 'nil (same-seq-of-sets '([(b 1 (8) ())]
                                                [(b 1 (8) ()) (g 1 (4) ())]
                                                [(b 1 (8) ()) (g 1 (4) ()) (h 1 (8) ())]
                                                [(b 1 (8) ()) (g 0 (4) (4)) (h 1 (8) ())]
                                                [(b 1 (8) ()) (g 0 (4) (4)) (h 1 (8) ()) (d 1 (7) ())]
                                                [(b 1 (8) ()) (g 0 (4) (4)) (h 1 (8) ()) (d 1 (7) ()) (a 1 (4) ())]
                                                [(b 1 (8) ()) (g 1 (4 (4)) (8)) (h 1 (8) ()) (d 1 (7) ()) (a 1 (4) ())]
                                                [(b 1 (8) ()) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 1 (7) ()) (a 1 (4) ())]
                                                [(b 1 (8) ()) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 1 (7) ()) (a 1 (4) ()) (c 1 (6) ())]
                                                [(b 1 (8) ()) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 1 (7) ()) (a 1 (4) ()) (c 1 (6) ()) (f 1 (3) ())]
                                                [(b 1 (8) ()) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 0 (2) (7)) (a 1 (4) ()) (c 1 (6) ()) (f 1 (3) ())]
                                                [(b 1 (8) ()) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 0 (2) (7)) (a 1 (4) ()) (c 1 (6) ()) (f 1 (3) ()) (e 1 (5) ())]
                                                [(b 1 (8) ()) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 0 (2) (7)) (a 0 (4) (6)) (c 1 (6) ()) (f 1 (3) ()) (e 1 (5) ())]
                                                [(b 0 (4) (8)) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 0 (2) (7)) (a 0 (4) (6)) (c 1 (6) ()) (f 1 (3) ()) (e 1 (5) ())]
                                                [(b 0 (4) (8)) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 0 (2) (7)) (a 0 (4) (6)) (c 1 (6) ()) (f 0 (3) (6)) (e 1 (5) ())]
                                                [(b 1 (4 (3)) (8)) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 0 (2) (7)) (a 0 (4) (6)) (c 1 (6) ()) (f 0 (3) (6)) (e 1 (5) ())]
                                                [(b 1 (4 (3)) (8)) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 1 (5 (2)) (7)) (a 0 (4) (6)) (c 1 (6) ()) (f 0 (3) (6)) (e 1 (5) ())])))

(check-part 'a (/ 1 5) (quads->medians empty-stream) is empty-stream)
(check-part 'b (/ 1 5) (quads->medians (stream '[(a 1 (4) ())])) just-conds 'nil (stream-equals? '([(a . 4)])))
(check-part 'c (/ 1 5) (quads->medians (stream '[(a 1 (4) ())]
                                               '[(a 1 (4) ()) (b 1 (1) ())]
                                               '[(a 0 (2) (4)) (b 1 (1) ())]))
            just-conds 'nil (same-seq-of-sets '([(a . 4)]
                                                [(a . 4) (b . 1)]
                                                [(a . 3) (b . 1)])))
(check-part 'd (/ 1 5) (quads->medians (stream '[(d 1 (3 (2)) (7)) (c 0 (6) (9)) (f 1 (4) ()) (b 1 (4) ()) (e 0 (2) (6)) (a 1 (3) ())]
                                               '[(d 1 (3 (2)) (7)) (c 0 (6) (9)) (f 0 (1) (4)) (b 1 (4) ()) (e 0 (2) (6)) (a 1 (3) ())]))
            just-conds 'nil (same-seq-of-sets '([(d . 3) (c . 15/2) (f . 4)   (b . 4) (e . 4) (a . 3)]
                                                [(d . 3) (c . 15/2) (f . 5/2) (b . 4) (e . 4) (a . 3)])))
(check-part 'e (/ 1 5) (quads->medians (stream '[(b 0 (4) (8)) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 0 (2) (7)) (a 0 (4) (6)) (c 1 (6) ()) (f 0 (3) (6)) (e 1 (5) ())]
                                               '[(b 1 (4 (3)) (8)) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 0 (2) (7)) (a 0 (4) (6)) (c 1 (6) ()) (f 0 (3) (6)) (e 1 (5) ())]
                                               '[(b 1 (4 (3)) (8)) (g 0 (4 (4)) (6 (8))) (h 1 (8) ()) (d 1 (5 (2)) (7)) (a 0 (4) (6)) (c 1 (6) ()) (f 0 (3) (6)) (e 1 (5) ())]))
            just-conds 'nil (same-seq-of-sets '([(b . 6) (g . 5) (h . 8) (d . 9/2) (a . 5) (c . 6) (f . 9/2) (e . 5)]
                                                [(b . 4) (g . 5) (h . 8) (d . 9/2) (a . 5) (c . 6) (f . 9/2) (e . 5)]
                                                [(b . 4) (g . 5) (h . 8) (d . 5) (a . 5) (c . 6) (f . 9/2) (e . 5)])))
