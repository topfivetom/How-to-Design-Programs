;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname chapter-12) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))
;; sort : list-of-numbers -> list-of-numbers (sorted)
;; to create a list of numbers with the same numbers as
;; alon sorted in descending order
(define (sort alon)
  (cond
    [(empty? alon) empty]
    [(cons? alon) (insert (first alon) (sort (rest alon)))]))

;; insert : number list-of-numbers (sorted) -> list of numbers (sorted)
;; to create a list of numbers from n andthe numbers on
;; alon that is sorted in descending orer; alon is sorted
(define (insert n alon)
  (cond
    [(empty? alon) (cons n empty)]
    [else (cond
            [(>= n (first alon)) (cons n alon)]
            [(< n (first alon)) (cons (first alon) (insert n (rest alon)))])]))

(define-struct mail (from date message))

;; sort-mail-by-date : list-of-mail -> list-of-mail (sorted)
;; to sort messages by their dates in descending order
(define (sort-mail alom)
  (cond
    [(empty? alom) empty]
    [(cons? alom) (insert (first alom) (sort (rest alom)))]))

(define (insert-mail m alom)
  (cond
    [(empty? alom) (cons m empty)]
    [else (cond
            [(>= (mail-date m) (mail-date (first alom))) (cons m alom)]
            [(< (mail-date m) (mail-date (first alom)))
             (cons (first alom) (insert m (rest alom)))])]))


(define (search-sorted n alon)
  (cond
    [(or (empty? alon) (> (first alon) n)) false]
    [else (or (= (first alon) n) (search-sorted n (rest alon)))]))

;; arrangements : list-of-symbols -> list-of-words
;; to produce all the orderings of the list of symbols
(define (arrangements a-word)
  (cond
    [(empty? a-word) (cons empty empty)]
    [else (interlace (first a-word) (arrangements (rest a-word)))]))

;; insert-everywhere/in-all-words : symbol list-of-words ->
(define (interlace a-symbol alow)
  (cond
    [(empty? alow) (list a-symbol)]
    [(symbol? (first alow)) (append (list (cons a-symbol alow))
                                    (cons (first alow) (interlace a-symbol (rest alow))))]
    [else (append (interlace a-symbol (first alow))
                                 (interlace a-symbol (rest alow)))]))