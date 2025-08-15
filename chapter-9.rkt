;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname chapter-9) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))
(define (contains-doll? a-list-of-symbols)
  (cond
    [(empty? a-list-of-symbols) false]
    [(symbol=? (first a-list-of-symbols) 'doll) true]
    [else (contains-doll? (rest a-list-of-symbols))]))

(define (contains? a-symbol a-list)
    (cond
      [(empty? a-list) false]
      [(symbol=? (first a-list) a-symbol) true]
      [else (contains? (rest a-list) a-symbol)]))

(define (sum a-list-of-nums)
  (cond
    [(empty? a-list-of-nums) 0]
    [else (+ (first a-list-of-nums) (sum (rest a-list-of-nums)))]))

(define (how-many-symbols a-list-of-symbols)
  (cond
    [(empty? a-list-of-symbols) 0]
    [else (+ (cond
               [(symbol? (first a-list-of-symbols)) 1]
               [else 0])
             (how-many-symbols (rest a-list-of-symbols)))]))

(define (dollar-store? a-list-of-numbers threshold)
  (cond
    [(empty? a-list-of-numbers) true]
    [else (and (> threshold (first a-list-of-numbers))
               (dollar-store? (rest a-list-of-numbers) threshold))]))

(define (check-range2 a-list-of-temps low-range upper-range)
  (cond
    [(empty? a-list-of-temps) true]
    [else (and (and (<= low-range (first a-list-of-temps))
                    (>= upper-range (first a-list-of-temps)))
               (check-range2 (rest a-list-of-temps) low-range upper-range))]))


(define (convert a-list-of-digits)
  (cond
    [(empty? a-list-of-digits) 0]
    [else (+ (first a-list-of-digits)
             (* 10 (convert (rest a-list-of-digits))))]))

(define (delta last-inventory new-inventory)
  (cond
    [(empty? last-inventory) empty]
    [else (cons (- (first last-inventory) (first new-inventory))
                 (delta (rest last-inventory) (rest new-inventory)))]))

(define (draw-circles a-list-of-radiuses)
  (cond
    [(empty? a-list-of-radiuses) true]
    [else (and (draw-circle (make-posn 150 150) (first a-list-of-radiuses) 'red)
               (draw-circles (rest a-list-of-radiuses)))]))