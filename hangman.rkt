;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname hangman) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))

(start 300 300)

(define (draw-next-part part)
  (cond
    [(symbol=? part 'right-leg) (draw-solid-line (make-posn 150 200) (make-posn 225 250))]
    [(symbol=? part 'left-leg) (draw-solid-line (make-posn 150 200) (make-posn 75 250))]
    [(symbol=? part 'left-arm) (draw-solid-line (make-posn 150 100) (make-posn 75 50))]
    [(symbol=? part 'right-arm) (draw-solid-line (make-posn 150 100) (make-posn 225 50))]
    [(symbol=? part 'body) (draw-solid-line (make-posn 150 100) (make-posn 150 200))]
    [(symbol=? part 'head) (draw-circle (make-posn 150 50) 50)]
    [(symbol=? part 'noose) (draw-circle (make-posn 100 50) 100 'red)]
    ))

;; Where a b c are symbols
(define-struct word (a b c))

;; reveal: symbol symbol symbol -> symbol
;; to reveal whether a guess is correct and return a new status
(define (reveal chosen status guess)
  (cond
    [(symbol=? guess word-a) (make-word guess (word-b status) (word-c status))]
    [(symbol=? guess word-b) (make-word (word-a status) guess (word-c status))]
    [(symbol=? guess word-c) (make-word (word-a status) (word-b status) guess)]
    ))