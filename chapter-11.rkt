;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname chapter-11) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))

;; hellos: N -> list of symbols
;; to create a list of n copeies of 'hello
(define (hellos n)
  (cond
    [(= 0 n) empty]
    [else (cons 'hello (hellos (- n 1)))]))

;; repeats: N symbol -> list of symbols
;; to create a list of n copies of a symbol
(define (repeats n a-symbol)
  (cond
    [(= 0 n) empty]
    [else (cons a-symbol (repeats (- n 1) a-symbol))]))

;; f : number -> number
(define (f x)
  (+ (* 3 (* x x))
     (+ (* -6 x)
        -1)))

(define (tabulate-f n)
  (cond
    [(zero? n) empty]
    [else (cons (f n) (tabulate-f (- n 1)))]))

;; radnom-n-m : integer integer -> integer
;; Generates a random number in the range n <= x < m
;; Assume: n < m
(define (random-n-m n m)
  (+ (random (- m n)) n))


(define WIDTH 300)

(define HEIGHT 300)

;; Exercise 11.5
;; visualize-riot : N -> boolean
;; to display a grid and N randomly spaced red dots
;; representing a riot
(define (visualize-riot n)
  (and (draw-grid 10 10)
       (draw-balloons n)))

;; draw-grid : N N -> boolean
;; draw a grid to canvas given a number of rows and columns
(define (draw-grid rows cols)
  (and (draw-rows rows (/ HEIGHT rows))
       (draw-cols cols (/ WIDTH cols))))

(define (draw-rows rows space)
  (cond
    [(zero? rows) true]
    [else (and (draw-solid-line (make-posn 0 (* rows space))
                                (make-posn WIDTH (* rows space)))
               (draw-rows (- rows 1) space))]))

(define (draw-cols cols space)
  (cond
    [(zero? cols) true]
    [else (and (draw-solid-line (make-posn (* cols space) 0)
                                (make-posn (* cols space) HEIGHT))
               (draw-cols (- cols 1) space))]))

(define (draw-balloons n)
  (cond
    [(zero? n) true]
    [else (and (draw-solid-disk (make-posn (random WIDTH)
                                           (random HEIGHT))
                                5 'red)
               (draw-balloons (- n 1)))]))

;(start WIDTH HEIGHT)
;(visualize-riot 30)

;; product : integer integer -> integer
;; takes two numbers and makes the factorial in there range
;; between them where m > n
(define (product n m)
  (cond
    [(= m n) 1]
    [else (* m (product n (- m 1)))]))

;(product 3 4)

(define (prime? n i)
  (cond
    [(= 1 i) true]
    [else (and (not (zero? (remainder n i)))
               (prime? n (- i 1)))]))

(prime? 6 3)
(prime? 5 3)
