;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname chapter-10) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))
(define (wage h)
  (* 12 h))

;; hours->wages : list-of-numbers -> list-of-numbers
;; to create a list of weekly wages from a list of weekly hours (alon)
(define (hours->wages alon)
  (cond
    [(empty? alon) empty]
    [else (cons (wage (first alon)) (hours->wages (rest alon)))]))


(define (eliminate-exp threshold a-list-of-prices)
  (cond
    [(empty? a-list-of-prices) empty]
    [else (cond
       [(> threshold (first a-list-of-prices))
        (cons (first a-list-of-prices)
              (eliminate-exp threshold (rest a-list-of-prices)))]
       [else (cons empty
                   (eliminate-exp threshold (rest a-list-of-prices)))])]))