;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname chapter-17) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))
(define (replace-eol-with alonl alon2)
  (cond
    ((empty? alonl) alon2)
    (else (cons (first alonl) (replace-eol-with (rest alonl) alon2)))))

;; our-append : list list list -> list
;; to append three lists together
(define (our-append alon1 alon2 alon3)
  (cond
    ((empty? alon1) (replace-eol-with alon2 alon3))
    (else (replace-eol-with alon1 (replace-eol-with alon2 alon3)))))

;; cross : list-of-symbols list-of-numbers -> list-of-pairs
;; to produce all possible pairs of symbols and numbers
(define (cross alon alos)
  (cond
    ((or (empty? alos) (empty? alon)) empty)
    (else (append (list (list (first alon) (first alos)))
                  (cross (list (first alon)) (rest alos))
                  (cross (rest alon) alos)))))

;; hours -> wages : list-of-numbers list-of-numbers -> list-of-numbers
;; to construct a new list by multiplying the correspond items on
;; alon1 alon2
;; ASSUMPTION: the two lists are of equal length
(define (hours->wages alon1 alon2)
  (cond
    ((empty? alon1) empty)
    (else (cons (weekly-wage (first alon1) (first alon2))
                (hours->wages (rest alon1) (rest alon2))))))

;; weekly-wage : number number -> number
;; to compute the weekly wage from pay-rate and hours-worked
(define (weekly-wage pay-rate hours-worked)
  (* pay-rate hours-worked))

(define-struct phone-record (name number))

;; zip : list-of-names list-of-phone-numbers -> list-of-phone-records
;; to construct a list of phone records from two lists of names and numbers
(define (zip list-of-names list-of-numbers)
  (cond
    ((empty? list-of-names) empty)
    (else (cons (make-phone-record (first list-of-names) (first list-of-numbers))
                (zip (rest list-of-names) (rest list-of-numbers))))))

;; list-pick : list-of-symbols N[>= 1] -> symbol
;; to determine the nth symbol from alos, counting from 1
;; signals an error if there is no nth itme
(define (list-pick alos n)
  (cond
    [(empty? alos) (error 'list-pick "list too short")]
    [(= n 1) (first alos)]
    [(> n 1) (list-pick (rest alos) (sub1 n))]))

;; list-pick : list-of-symbols N[>= 1] -> symbol
;; to determine the nth symbol from alos, counting from 1
;; signals an error if there is no nth itme
(define (list-pick0 alos n)
  (cond
    [(and (= n 0) (empty? alos)) (error 'list-pick0 "list too short")]
    [(and (> n 0) (empty? alos)) (error 'list-pick0 "list too short")]
    [(and (= n 0) (cons? alos)) (first alos)]
    [(and (> n 0) (cons? alos)) (list-pick0 (rest alos) (sub1 n))]))

;; merge : list-of-number list-of-number -> list-of-numbers
;; to produce a sorted list of numbers from two sorted lists
(define (merge alon1 alon2)
  (cond
    [(empty? alon1) alon2]
    [(empty? alon2) alon1]
    [(< (first alon1) (first alon2))
     (cons (first alon1) (merge (rest alon1) alon2))]
    [else (cons (first alon2) (merge alon1 (rest alon2)))]))

;; gift-pick : list-of-names -> list-of-names
;; to pick a "random" non-identity arrangement of names
;(define (gift-pick names)
;  (random-pick
;    (non-same names (arrangements names))))



;; list=? : list-of-numbers list-of-numbers -> boolean
;; to determine whether a-list and another-list
;; contain the same numbers in the sam eorder
(define (list=? a-list another-list)
  (cond
    [(empty? a-list) (empty? another-list)]
    [(cons? a-list)
     (and (cons? another-list)
          (and (= (first a-list) (first another-list))
               (list=? (rest a-list) (rest another-list))))]))

;; contains-same-numbers : list-of-number list-of-number -> boolean
;; to determine whether the same numbers are in a list regardless of order
;(define (contains-same-numbers alon1 alon2)
;  (cond
;    [(empty? alon1) (empty? alon2)]
;    [(and (cons? alon1) (cons? alon2))
;     (cond
;       []
;          (or (= (first alon1) (first alon2))
;              ]))

