#lang racket

(define member?
  (lambda (a lat)
    (cond
      ((null? lat) #f)
      (else (or (eq? (car lat) a)
                (member? a (cdr lat)))))))

(define rember
  (lambda (a lat)
    (cond
      ((null? lat) '())
      ((eq? a (car lat)) (cdr lat))
      (else (cons (car lat)
             (rember a (cdr lat)))))))

(define firsts
  (lambda (l)
    (cond
      ((null? l) '())
      (else (cons (car (car l))
                  (firsts (cdr l)))))))

(define (insertR new old lat)
  (cond
    ((null? lat) '())
    ((eq? (car lat) old) (cons old (cons new (cdr lat))))
    (else (cons (car lat) (insertR new old (cdr lat))))))


(define (insertL new old lat)
  (cond
    ((null? lat) '())
    ((eq? (car lat) old) (cons new lat))
    (else (cons (car lat) (insertL new old (cdr lat))))))

(define (subst new old lat)
  (cond
    ((null? lat) empty)
    ((eq? (car lat) old) (cons new (cdr lat)))
    (else (cons (car lat) (subst new old (cdr lat))))))

(define (multirember a lat)
  (cond
    ((null? lat) empty)
    ((eq? a (car lat)) (multirember a (cdr lat)))
    (else (cons (car lat) (multirember a (cdr lat))))))

(define (multi-insertR new old lat)
  (cond
    ((null? lat) '())
    ((eq? (car lat) old) (cons old (cons new (multi-insertR new old (cdr lat)))))
    (else (cons (car lat) (multi-insertR new old (cdr lat))))))

(define (multi-insertL new old lat)
  (cond
    ((null? lat) '())
    ((eq? (car lat) old) (cons new (cons old (multi-insertL new old (cdr lat)))))
    (else (cons (car lat) (multi-insertL new old (cdr lat))))))

(define (multi-subst new old lat)
  (cond
    ((null? lat) empty)
    ((eq? (car lat) old) (cons new (multi-subst new old (cdr lat))))
    (else (cons (car lat) (multi-subst new old (cdr lat))))))

