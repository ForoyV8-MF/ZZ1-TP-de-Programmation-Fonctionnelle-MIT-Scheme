(letrec ((f (lambda (n)
             (if (or (= n 0) (= n 1)) 1
                 (* n (f (- n 1)))
                 )))) (f 5))

(let ((g (lambda (x y) (+ x (* 2 y))))) (g 5 2))

(letrec ((fact
       (lambda (n)
         (if (zero? n)
             1
             (* n (fact(- n 1))))))) (fact 5))

(letrec ((Paire? (lambda (n) (if (= n 0) #t (Impaire? (- n 1)))))
         (Impaire? (lambda (n) (if (= n 0) #f (Paire? (- n 1)))))
         ) (Paire? 4) )

(let ((x 2)) x)

(let ((x 'a) (L '(1 2))) (cons x L))

(letrec ((iot (lambda (m)
              (if (= m 1) (list 1) (append (iot (- m 1)) (list m)))
              ))) (iot 5))

(letrec ((Premier (lambda (L n)
                     (if (zero? n) () (cons (car L) (Premier (cdr L) (- n 1))))
                    )))
  (Premier '('a 4 3 9 'x 'f 48) 7))

(define (Longueur L) (if (null? L) 0 (+ 1 (Longueur (cdr L)))))

(Longueur '(1 2 3 4 5 6))

(letrec ((Premier (lambda (L n)
                     ((if (< n 0) ())
                      (if (> n (Longueur L)) L)
                      (if (zero? n) () (cons (car L) (Premier (cdr L) (- n 1)))))
                    )))
  (Premier '('a 4 3 9 'x 'f 48) 7)
  )

(let* ((L '(1 2 3 4 5))) L)

(define (Renvoit L) L)
(renvoit '(1 2 3 4 5 6))

(define (superieur x y) (if (< x y) (* x y)) (if (= x y) (* 8 x)))
(superieur 3 2)

(letrec ((Premier (lambda (L n)
                     (cond
                      ((< n 0) ())
                      ((> n (Longueur L)) L)
                      ((if (zero? n) () (cons (car L) (Premier (cdr L) (- n 1))))))
                    )))
  (Premier '('a 4 3 9 'x 'f 48) 4)
  )

(letrec ((Slice (lambda (L n p)
                  (cond
                   ((> n p) (Slice L p n))
                   ((and (> n 1) (caa) (Slice (cdr L) (- n 1) p))
                   ((> (- p n) 0) (cons (car L) (Slice (cdr L) (+ n 1) p)))
                   ((= n p) (car L))
                   )
                  ))) (Slice '(4 4 3 9 78 7 48) 2 4)))

(define (Position L i) (if (= i 1) (car L)
                           (Position (cdr L) (- i 1))))
(Position '(1 2 3 4 5 6) 1)

(letrec ((Slice (lambda (L n p)
                  (cond
                   ((> n p) (Slice L p n))
                   ((> n 1) (Slice (cdr L) (- n 1) p))
                   ((= n p) (list (car L)))
                   (else (append (Slice L n (- p 1)) (list (Position L p))))
                   )))) (Slice '(4 4 3 9 78 7 48) 4 6))

(define couleur (lambda (cheval H4)
                  (append-map (lambda (blanc)
                                (if (cheval blanc) (list blanc) '()))
                              H4) ))

(let ((P '(1 2 3 4 5 6))) P)

(define (EvPol L x)
  (if (Null? (cdr L)) (* x (car L))
      (+ (car L) (* x (EvPol (cdr L) x)))
      ))

(EvPol '(1 2 3 4 5 6) 5)

(define (fp P) (if (NULL? (cdr P)) (list (car P) '* 'x)
                   (append (list (car P) '* 'x '+) (fp (cdr P)))
                   ))

(fp '(1 2 5 4 5 6))

(let* ((x 2) (y 3)) (list x '+ y))
(let* ((x 1) (y 2) (z (+ x y))) (list x '+ y '= z))

(define (Coupe L)
  (if (Null? (cdr L)) (car L)
      (list (list ((car L)) (cdr L)) (list ((car L)) ((cadr L)) (Coupe (cdr L))))))

(Coupe '(1 2 3 4))

(define (superieur2 x) (if (> x 2) #t #f))
(superieur2 4)

(define (All P L)
  (cond
   ((Null? L) #t)
   ((P (car L)) (All P (cdr L)))
   (else #f)
   ))

(All (lambda (x) (if (> x 2) #t #f)) '(4 5 6 9 1 5 6 8 9 6))

(define (LigneOK? L) (cond ((NULL? (cdr L)) #t)
                           ((= (car L) (cadr L)) #f)
                           (else (LigneOK? (cdr L)))
                           ))

(LigneOK? '(1 2 3 4 5 6 5 9 8 7))
(LigneOK? '(1 2 3 5 5 6 4 8 8))

(define (Transpose L) (append-map car L))
(Transpose '('(1 2 3) '(4 5 6) '(7 8 9)))

(append-map + '(1 2 3) '(4 5 6))
(apply + '(1 2 3 4 5))
(append-map + '(1 2 3) '(1 2 3))
(append-map + '(1 2 3) '(1 2 3))

(append-map list '(1 2 3) ' (4 5 6) '(7 8 9))
(map car '((1 2 3)))
(map list '('(1 2 3) '(4 5 6)))

(define (Cmin M) (apply  M))
(Cmin '((1 2) (3 4) (5 6)))

(define (divE n p)
              (cond
               ((= n p) 1)
               ((< n p) 0)
               ((> n p) (+ 1 (divE (- n p) p)))))

(divE 15 5)
(>= 4 3)

(letrec ((chocolats (lambda (n p)
                      (cond
                       ((or (<= n 0) (<= p 0)) 0)
                       ((< n p) n)
                       ((= n p) (+ n 1))
                       (else (+ (* (divE n p) p) (chocolats (+ (- n (* (divE n p) p )) (divE n p)) p)))
                      )))) (chocolats 9 2))

(define (SR L B A)
  (
  (if (Null? L) ())
  (if (P (car L)) (cons (car L) (Verif P (cdr L))))))
(define (Verif P L))

(letrec ((Feur (Lambda (n)
                       (0c10ond ((= n 0) ())
                             (else
                              (append
                              (cons   '(0) (Feur (- n 1)))
                                    (append '(1) (Feur (- n 1)))
                                    ))))))
  (Feur 2))

(define (Position2 n L)
  (cond
   ((= n 1) (car L))
   ((> n 1) (Position2 (- n 1) (cdr L)))
   ))

(Position 4 '(1 2 3 '- 5 6 7 8 ))

(letrec ((Slicing (lambda (N S)
                    (cond ((Null? N) ())
                          (else
                           (cons (Position (car N) S) (Slicing (cdr n) S))
                           ))))) (Slicing '(1 4 7) '('+ 2 3 128 5 6 'A 8 9)))

(define (NConsec_1? L)
  (cond
   ((Null? (cdr L)) #t)
   ((= (car L) (cadr L) 1) #f)
   (else (NConsec_1? (cdr L)))
   ))
(NConsec_1? '(0 1 0 1 0 1 0 1 0 0 1 0 0 1))
(NConsec_1? '(1 0 1 0 0 1 0 1 1 1))

(define (Creator n)
  (cond
   ((= n 0) ())
   (else  (list (cons 0 (Creator (- n 1))) (cons 1 (Creator (- n 1)))))
         ))
(Creator 2)

(cons 1 (cons 0 ()))
(list '(0 1 0) '(1 0 1))

(map cons (0 '((1 2 3) (4 5 6) (7 8 9))))

(min 1 2 3)

(define (MinP L)
  (cond ((Null? L) ())
        (else (cons (apply min (car L)) (MinP (cdr L))))
        ))
(MinP '((1 2 3) (5 6 78) (5 4 6 8 5 2) (1 1 23 3 6 9 5 47)))

(map car '((1 2 3) (4 5 6) (7 8 9)))

(letrec ((Transpose (lambda (M)
                      (cond
                       ((Null? (car M)) ())
                       (cons (map car M) (Transpose (map cdr M)))
                       ))))
  (Transpose '((1 2 3) (4 5 6) (7 8 9))))

(map cdr '((1 2 3) (4 5 6) (7 8 9)))
