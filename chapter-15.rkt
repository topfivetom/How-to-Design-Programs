;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname chapter-15) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))

;; Youngest Generation
(define-struct parent (children name date eyes))

(define Gustav (make-parent empty 'Gustav 1988 'brown))

(define Fred&Eva (list Gustav))

;; Middle Generation
(define Adam (make-parent empty 'Adam 1950 'yellow))
(define Dave (make-parent empty 'Dave 1955 'black))
(define Eva (make-parent Fred&Eva 'Eva 1965 'blue))
(define Fred (make-parent Fred&Eva 'Fred 1966 'pink))

(define Carl&Bettina (list Adam Dave Eva))

;; Oldest Generation
(define Carl (make-parent Carl&Bettina 'Carl 1926 'green))
(define Bettina (make-parent Carl&Bettina 'Bettina 1926 'green))

;; blue-eyed-descendant? : parent -> boolearn
;; to determine whether a-parent or any of its descendants (children,
;; granchildren, and so on) have 'blue in th eyes field
(define (blue-eyed-descendant? a-parent)
  (cond
    [(symbol=? (parent-eyes a-parent) 'blue) true]
    [else (blue-eyed-children? (parent-children a-parent))]))

;; blue-eyed-children? : list-of-children -> boolean
;; to determine wheteher any of the structures in aloc is blue-eyed
;; or has any blue-eyeed descendants
(define (blue-eyed-children? aloc)
  (cond
    [(empty? aloc) false]
    [else (or (blue-eyed-descendant? (first aloc))
              (blue-eyed-children? (rest aloc)))]))

;(boolean=? (blue-eyed-descendant? Gustav) false)
;(boolean=? (blue-eyed-descendant? Eva) true)
;(boolean=? (blue-eyed-descendant? Bettina) true)

;; eye-colors : parent -> list
;; to make a list of eye-colors in a parent's tree
;; eye color's may occur multiple times
(define (eye-colors a-parent)
  (cond
    [(empty? (parent-children a-parent)) (list (parent-eyes a-parent))]
    [else (cons (parent-eyes a-parent) (childs-eyes (parent-children a-parent)))]))

;; childs-eyes : list -> list
;; to extract the eye colors from a list of children
(define (childs-eyes aloc)
  (cond
    [(empty? aloc) empty]
    [else (append (eye-colors (first aloc)) (childs-eyes (rest aloc)))]))


