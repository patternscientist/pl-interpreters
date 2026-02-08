#lang eopl

(define in-S?
  (lambda (n)
    (if (zero? n) #t
        (if (>= (- n 3) 0)
            (in-S? (- n 3))
            #f))
    ))

; list-length: List -> Int
; usage: (list-length lst) = the length of lst
(define (list-length lst)
  (if (null? lst)
      0
      (+ 1 (list-length (cdr lst)
                        )
         )
      )
  )

; nth-element: List * Int -> SchemeVal
; usage: (nth-element n lst) = the nth element of lst
(define (nth-element lst n)
  (if (null? lst)
      (report-list-too-short n)
      (if (zero? n)
          (car lst)
          (nth-element (cdr lst) (- n 1))
          )
      )
  )

(define report-list-too-short
  (lambda (n)
    (eopl:error 'nth-element
                "List too short by ~s elements. ~%" (+ n 1))
    )
  )

; remove-first: Sym * Listof(Sym) -> Listof(Sym)
; usage: (remove-first s lst) = lst with the first occurrence of s removed
(define remove-first
  (lambda (s lst)
    (if (null? lst)
        '()
        (if (eqv? s (car lst))
            (cdr lst)
            (cons (car lst)
                  (remove-first s (cdr lst))
                  )
            )
        )
    )
  )

; remove: Sym * Listof(Sym) -> Listof(Sym)
; usage:  (remove s lst)= lst with all occurrences of s removed
(define remove
  (lambda (s lst)
    (if (null? lst)
        '()
        (if (eqv? s (car lst))
            (remove s (cdr lst))
            (cons (car lst)
                  (remove s (cdr lst))
                  )
            )
        )
    )
  )


; helper functions
(define (snoc lst x)
  (if (null? lst)
      (cons x '())
      (cons (car lst) (snoc (cdr lst) x))
      )
  )

(define (reverse lst)
  (if (null? lst)
      '()
      (snoc (reverse (cdr lst)) (car lst))
      )
  )

(define (singleton x) (cons x '()))

(define (pair x y) (cons x (singleton y)))

(define (fst pair) (car pair))

(define (snd pair) (car (cdr pair)))

(define head car)

(define tail cdr)

(define (singleton? lst) (and (list? lst)
                              (not (null? lst))
                              (null? (tail lst))
                              )
  )

(define (pair? lst) (singleton? (tail lst)))

; exercises

; exercise 1.15
(define (duple n x) (if (zero? n)
                        '()
                        (cons x
                              (duple (- n 1)
                                 x)
                          )
                        )
  )

; exercise 1.16
(define (invert lst)
  (if (null? lst)
      '()
      (cons
       (pair (snd (car lst)) (fst (car lst)))
       (invert (cdr lst))
       )
      )
  )

; exercise 1.17
(define (down lst)
  (if (null? lst)
      '()
      (cons (singleton (car lst)) (down (cdr lst)))
      )
  )

; exercise 1.18
(define (swapper s1 s2 slist)
  (if (null? slist)
      '()
      (cons (cond ((not (symbol? (head slist))) (swapper s1 s2 (head slist)))
                  ((eqv? s1 (head slist)) s2)
                  ((eqv? s2 (head slist)) s1)
                  (else (head slist)))
            (swapper s1 s2 (tail slist))
       )
     )
  )


; exercise 1.19
(define (list-set lst n x)
  (if (= n 0)
      (cons x lst)
      (cons (head lst) (list-set (tail lst) (- n 1) x))
     )
  )


; exercise 1.20
(define (count-occurrences s slist)
  (if (null? slist)
      0
      (+
       (if (symbol? (head slist))
           (if (eqv? s (head slist))
               1
               0)
           (count-occurrences s (head slist))
          )
       (count-occurrences s (tail slist))
       )
      )
  )

; exercise 1.21
(define (product sos1 sos2)
  (cond ( (null? sos1) '() )
        ( (null? sos2) '() )
        ( (singleton? sos1) (cons (pair (head sos1) (head sos2)) (product sos1 (tail sos2))) )
        ( (singleton? sos2) (cons (pair (head sos1) (head sos2)) (product (tail sos1) sos2)) )
        ( else (append (product (singleton (head sos1)) sos2) (product (tail sos1) sos2)))
        )
  )

; exercise 1.22
(define (filter-in pred lst)
  (if (null? lst)
      '()
      (if (pred (head lst))
          (cons (head lst) (filter-in pred (tail lst)))
          (filter-in pred (tail lst))
          )
      )
  )

; exercise 1.23
(define (list-index-helper acc pred lst)
  (if (null? lst)
      #f
      (if (pred (head lst))
          acc
          (list-index-helper (+ 1 acc) pred (tail lst))
          )
      )
  )
(define (list-index pred lst)
  (list-index-helper 0 pred lst))

; exercise 1.24
(define (every? pred lst)
  (if (null? lst)
      #t
      (if (pred (head lst))
          (every? pred (tail lst))
          #f)
      )
  )

; exercise 1.25
(define (exists? pred lst)
  (if (null? lst)
      #f
      (if (pred (head lst))
          #t
          (exists? pred (tail lst))
          )
      )
  )

; exercise 1.26
(define (up lst)
  (if (null? lst)
      '()
      (append (if (list? (head lst))
                  (head lst)
                  (singleton (head lst)))
              (up (tail lst))
              )
      )
  )

; exercise 1.27
(define (flatten slist)
  (if (null? slist)
      '()
      (append (if (list? (head slist))
                  (flatten (head slist))
                  (singleton (head slist)))
              (flatten (tail slist))
              )
      )
  )

; exercise 1.28
(define (merge loi1 loi2)
  (cond ( (null? loi1) loi2 )
        ( (null? loi2) loi1 )
        ( else (if (< (head loi1) (head loi2))
                   (cons (head loi1) (merge (tail loi1) loi2))
                   (cons (head loi2) (merge loi1 (tail loi2))))  )
        )
  )

; exercise 1.29
(define (split-helper n loi1 loi2)
  (if (zero? n)
      (pair loi1 loi2)
      (split-helper (- n 1)
                    (snoc loi1 (head loi2))
                    (tail loi2)
                    )
      )
  )

(define (split loi)
  (if (even? (list-length loi))
      (split-helper (/ (list-length loi) 2)
                    '()
                    loi)
      (split-helper (/ (- (list-length loi) 1) 2)
                    '()
                    loi)
      )
  )

(define (sort loi)
  (cond ( (or (null? loi) (singleton? loi)) loi )
        ( (pair? loi) (pair (min (fst loi) (snd loi))
                            (max (fst loi) (snd loi))) )
        ( else (merge (sort (fst (split loi)))
                      (sort (snd (split loi)))) )
     )
  )

; exercise 1.30
(define (merge/predicate pred loi1 loi2)
  (cond ( (null? loi1) loi2 )
        ( (null? loi2) loi1 )
        ( else         (if (pred (head loi1) (head loi2))
                           (cons (head loi1) (merge/predicate pred (tail loi1) loi2))
                           (cons (head loi2) (merge/predicate pred loi1 (tail loi2)))) )
        )
  )

(define (sort/predicate pred loi)
  (cond ( (or (null? loi) (singleton? loi)) loi )
        ( (pair? loi) (if (pred (fst loi) (snd loi))
                          (pair (fst loi) (snd loi))
                          (pair (snd loi) (fst loi))) )
        ( else (merge/predicate pred
                                (sort/predicate pred (fst (split loi)))
                                (sort/predicate pred (snd (split loi)))) )
     )
  )

; exercise 1.31
(define (leaf i)
  i)

(define (interior-node s btree1 btree2)
  (list s btree1 btree2))

(define (leaf? btree)
  (not (list? btree)))

(define (lson btree)
  (head (tail btree)))

(define (rson btree)
  (head (tail (tail btree))))

(define (contents-of btree)
  (if (leaf? btree)
      btree
      (head btree))
  )

; exercise 1.32
(define (double-tree btree)
  (if (leaf? btree)
      (leaf (* 2 (contents-of btree)))
      (interior-node (contents-of btree)
                     (double-tree (lson btree))
                     (double-tree (rson btree)))
      )
  )

; exercise 1.33
(define (mark-leaves-helper acc btree)
  (if (leaf? btree)
      (leaf acc)
      (interior-node (contents-of btree)
                     (mark-leaves-helper (if (eqv? 'red (contents-of btree))
                                             (+ 1 acc)
                                             acc)
                                         (lson btree))
                     (mark-leaves-helper (if (eqv? 'red (contents-of btree))
                                             (+ 1 acc)
                                             acc)
                                         (rson btree))
                     )
      )
  )

(define (mark-leaves-with-red-depth btree)
  (mark-leaves-helper 0 btree))


; exercise 1.34
(define (path n bst)
  (cond ( (= (contents-of bst) n) '() )
        ( (> (contents-of bst) n) (cons 'left
                                        (path n (lson bst))) )
        ( else (cons 'right
                     (path n (rson bst))) )
        )
  )

; exercise 1.35
(define (leaf-count btree)
  (if (leaf? btree)
      1
      (+ (leaf-count (lson btree))
         (leaf-count (rson btree)))
      )
  )

(define (number-leaves-helper acc btree)
  (if (leaf? btree)
      (leaf acc)
      (interior-node (contents-of btree)
                     (number-leaves-helper acc
                                           (lson btree))
                     (number-leaves-helper (+ acc (leaf-count (lson btree)))
                                           (rson btree)))
      )
  )

(define (number-leaves btree)
  (number-leaves-helper 1 btree))

(define btree1
  (interior-node 'foo
                 (interior-node 'bar
                                (leaf 26)
                                (leaf 12))
                 (interior-node 'baz
                                (leaf 11)
                                (interior-node 'quux
                                               (leaf 117)
                                               (leaf 14)))))


; exercise 1.36
(define (g-helper acc x lst)
  (cons (pair acc (snd x))
        (if (null? lst)
            '()
            (g-helper (+ 1 acc)
                      (head lst)
                      (tail lst)))
        )
  )

(define (g x lst)
  (g-helper 0 x lst))

(define number-elements
  (lambda (lst)
    (if (null? lst) '()
      (g (list 0 (car lst)) (number-elements (cdr lst))))))

; chapter 2

; exercise 2.1

(define N 1223334444555554444333221) ; the bignum

; the interface
(define zero (lambda () '()))
(define is-zero? (lambda (n) (null? n)))
(define successor
  (lambda (n)
    (cond ( (null? n) '(1) )
          ( (> N (+ 1 (head n))) (cons (+ 1 (head n)) (tail n)) )
          ( else (cons 0 (successor (tail n))) )
          )
    )
  )
(define predecessor
  (lambda (n)
    (cond ( (null? n) '() ) ; my choice to make zero its own predecessor
          ( (and (singleton? n) (= 1 (head n))) '() )
          ( (>= (- (head n) 1) 0) (cons (- (head n) 1) (tail n) ))
          ( else (cons (- N 1) (predecessor (tail n))) )
          )
    )
  )

; factorial and its auxillaries
(define plus
  (lambda (n m)
    (if (is-zero? n)
        m
        (successor (plus (predecessor n) m))
        )
    )
  )

(define times
  (lambda (n m)
    (if (is-zero? n)
        (zero)
        (plus m (times (predecessor n) m))
        )
    )
 )

(define factorial
  (lambda (n)
    (if (is-zero? n)
        '(1)
        (times n (factorial (predecessor n)))
        )
    )
  )

; exercise 2.3

; diff-tree implementation
(define one
  (lambda () '(one)))
(define diff
  (lambda (dt1 dt2)
    (list 'diff dt1 dt2)))

; nat implementation
(define zero.
  (lambda () (diff (one) (one))))
(define is-zero?.
  (lambda (n) (equal? n (zero.))))
(define successor.
  (lambda (n)
    (if (is-zero?. n)
        (one)
        (diff n
              (diff (zero.) (one)))
        )
    )
  )
(define predecessor.
  (lambda (n)
    (if (is-zero?. n)
        (zero.)
        (diff n (one))
        )
    )
  )

; exercise 2.4

(define empty-stack
  (lambda () '()))
(define empty-stack?
  (lambda (s) (null? s)))
(define push
  (lambda (x s) (cons x s)))
(define pop
  (lambda (s) (tail s)))
(define top
  (lambda (s) (head s)))































































