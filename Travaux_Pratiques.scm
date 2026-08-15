(define carre
  (lambda (x)
    (* x x)))

(carre 6)

(define quad
  (lambda (x)
    (* x x x x)))

(quad 2)

(define cercle
 (lambda (r)
   (list (* 2 3.1416 r)
    (* 3.1416 (carre r)))))

(cercle 4)

(define fac
  (lambda (n)
   (if (= n 0)
       1
       (* n (fac (- n 1))))))

(fac 5)

(define som_int
  (lambda (n)
    (/ (* n (+ n 1)) 2)))

(som_int 5)

(define som_intR
  (lambda (n)
    (if (= n 0)
        0
        (+ n (som_intR(- n 1))))))

(som_intR 5)

(define long
  (lambda(L)
    (if (null? L)
        0
        (+ 1 (Long (cdr L)))
      )))

(long '(1 2 3 4))

(define inser_last
  (lambda (x L)
    (if (null? L)
        (list x)
        (cons (car L) (inser_last x (cdr L))))
  ))

(inser_last 8 '(1 2 3))

(define miroirS
  (lambda(L)
    (cond
     ((null? L) ())
     ((= (long L) 1) (list (car L)))
     (else (inser_last (car L) (miroirS (cdr L))))
    )))

(miroirS '(1 2 3 3 4 5 6 7 8 9))

(define miroirG
  (lambda (L)
    (cond
     ((null? L) ())
     ((list? (car L)) (inser_last (miroirG (car L)) (miroirG (cdr L))))
     (else (inser_last (car L) (miroirG (cdr L))))
    )))

(miroirG '(1 2 3 (4 5 6) 7 (8 9)))

(define carreL
  (lambda(L)
    (cond
     ((= (long L) 1) (list (carre (car L))))
     (else (inser_last (carre (car L)) (carreL (cdr L))))
    )))

(miroirS (carreL '(1 2 3 4 5 6 7 8 9 10)))

(define NbPos
  (lambda(L)
    (cond
     ((and (= (long L) 1) (> (car L) 0)) (list (car L)))
     ((<= (car L) 0) (NbPos (cdr L)))
     (else (inser_last (car L) (NbPos (cdr L))))
    )))

(miroirS (NbPos '(1 -5 8 7 -9 -50 51 4 -15 2)))

(define (Membre x L)
  (if (NUll? L)
      #f
      (if (equal? x (car L))
          #t
          (Membre x (cdr L))
        )))

(Membre 3 '(1 2 3 5 4 8 8 5 6 9 3 4))
(Membre 8 '(1 2 3 5 4 8 8 5 6 9 3 4))
(Membre 15 '(1 2 3 5 4 8 8 5 6 9 3 4))

(define (epure L)
  (if (NULL? L)
      ()
      (if (Membre (car L) (cdr L))
          (epure (cdr L))
          (cons (car L) (epure (cdr L)))
        )))

(epure '(1 1 2 2 5 5 6 7 9 8 98 8 8 8 4 5 6 9 2 1 3 5 6 5 8 4 7 7))

(define (inserSD x L)
  (if (member x L)
      L
      (cons x L)
    ))

(inserSD 3 '(1 3 2))
(inserSD 4 '(1 3 2))
      
(define (union1 L P)
  (if (NULL? L)
      P
      (inserSD (car L) (union1 (cdr L) P))
    ))

(define (union2 L P)
  (epure (append L P)
        ))

(union1 '(1 3 5 7) '(0 2 4 6 8 10))
(union2 '(1 3 5 7) '(0 2 4 6 8 10))

(define (inter L P)
  (if (NULL? L)
      ()
      (if (member (car L) P)
          (cons (car L) (inter (cdr L) P))
          (inter (cdr L) P)
        )))

(inter '(1 3 5 7) '(3 5 4 6 7 10))
(inter '(1 3 5 7) '(0 2 4 6 8 10))

(define (niv0 L)
  (if (NULL? L)
      ()
      (if (List? (car L))
          (union2 (car L) (niv0 (cdr L)))
          (cons (car L) (niv0 (cdr L)))
        )))

(niv0 '(1 2 3 4 5))
(niv0 '((1 2) (3) 4 5))

(define (zip L P)
  (if (NULL? L)
      ()
      (if (NULL? P)
          ()
          (inserSD (cons (car L) (list (car P))) (zip (cdr L) (cdr P)))
        )))

(define (zipMAP L P)
  (if (and (NULL? L) (NULL? P))
      ()
      (zipMAP (cdr L) (cdr P))
    ))

(define (zipF L P)
  (if (and (NULL? L) (NULL? P))
      ()
      (if (NULL? L)
          (cons () (car P))
          (if (NULL? P)
              (cons (car L) ()))
        )
    )
  (cons (car L) (car P))
)

(zip '(a 2 c) '(1 2 3))
(zip '(1 3 5 7) '(7 8 9))
(zip '(1 8) '(1 5 7 4))

(zipMAP '(o 5 m 5 l) '(r 7 v 3))

(zipF '(1 2 3 4 5) '(6 7 8 9 10))
(zipF '() '(1))

(define (mapKAR F L)
  (if (NULL? L)
      ()
      (cons (F (car L)) (mapKAR F (cdr L)))
  ))

(mapKAR (lambda (x) (+ x 3)) '(1 2 3 4 5))

(define (fibo n)
  (if (or (= n 0) (= n 1))
          1
          (if (< n 0)
              0
              (+ (fibo (- n 1)) (fibo (- n 2)))
            )))

(fibo 5)

(define (fiboL n)
  (if (or (= n 0) (= n 1))
      '(1 1)
      (let ((LM (fiboL (- n 1))))
        (cons (+ (car LM) (cadr LM)) LM))))

(fiboL 5)

(define (FiboC n)
  (if (= n 1)
      '(1 1)
      (let ((CM (fiboC (- n 1))))
        (list (+ (car CM) (cadr CM))
              (car CM)))
  ))

(fiboC 5)

(define derive
  (lambda(f)
  (lambda(h)
  (lambda(x)

    (/ (- (f (+ x h)) (f (- x h)))
      (* 2 h))

))))

(((derive cos) 0.1) 3)

(define (Colonne+1 L)
  (if (or (Null? L) (Null? (car L)))
      ()
      (cons (caar L) (Colonne+1 (cdr L)))
  ))

(define (Colonne-1 L)
  (if (or (Null? L) (Null? (car L)))
      ()
      (cons (cdar L) (Colonne-1 (cdr L)))
  ))

(define (ProduitLigne L V)
  (if (Null? L)
      0
      (+ (* (car L) (caar V)) (ProduitLigne (cdr L) (cdr V)))
  ))

(define (Trace L)
  (if (Null? L)
      0
      (+ (caar L) (Trace (Colonne-1 (cdr L))))
  ))

(define (Transposition L)
  (if (Null? (car L))
      ()
      (cons (Colonne+1 L) (Transposition (Colonne-1 L)))
  ))

(define (Produit_MV M V)
  (if (Null? M)
      ()
      (cons (ProduitLigne (car M) V) (Produit_MV (cdr M) V))
  ))

(Colonne+1 '((1 2 3) (4 5 6) (7 8 9)))
(Colonne-1 '((1 2 3) (4 5 6) (7 8 9)))

(ProduitLigne '(1 2 3) '((4) (5) (6)))
(Produit_MV '((1 2 3) (4 5 6) (7 8 9)) '((1) (2) (3)))

(Trace '((1 2 3) (4 5 6) (7 8 9)))
(Transposition '((1 2 3) (4 5 6) (7 8 9)))

(define (P E)
  (if (Null? E)
    '(())
  (let ((Res (P (cdr E))))
    (append Res (map (lambda(z) (cons (car E) z)) Res)))
  ))

(P '(1 2 3 a b c))

(define (AjoutComplet L A)
  (map (lambda(x) (map (lambda(y) (append y (list x))) L)) A)
)

(AjoutComplet '((1 2) (3 4) (5 6)) '(a b c))

(define (SommeR n) (RecN n 5 1 +))

(SommeR 4)

(define (RecN n Un0 n0 f)
  (if (= n n0)
  Un0
(f (RecN (- n 1) Un0 n0 f)n)))

(define (Succ S G)
(if (Equal? (caar G) S)
(if (Null? G) () (cons (list (list S)) (map (Succ (cadr G) G))))
(Succ S (cadr G))))

(define G '((D (A C)) (A (D C B)) (C (B)) (B ())))
(Succ 'D G)
