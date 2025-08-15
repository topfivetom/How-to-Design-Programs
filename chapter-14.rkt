;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-abbr-reader.ss" "lang")((modname chapter-14) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))


(define-struct child (father mother name date eyes))

;; Oldest Generation
(define Carl (make-child empty empty 'Carl 1926 'green))
(define Bettina (make-child empty empty 'Bettina 1926 'green))
(define Daphne (make-child empty empty 'Daphne 1924 'gray))

;; Middle Generation:
(define Adam (make-child Carl Bettina 'Adam 1950 'yellow))
(define Dave (make-child Carl Bettina 'Dave 1955 'black))
(define Eva (make-child Carl Bettina 'Eva 1965 'blue))
(define Fred (make-child empty Daphne 'Fred 1966 'pink))

;; Youngest Generation:
(define Gustav (make-child Fred Eva 'Gustav 1988 'brown))

;; blue-eyed-ancestor? : family-tree -> boolean
;; To determine in the person has a blue-eyed ancestor
(define (blue-eyed-ancestor? a-ftree)
  (cond
    [(empty? a-ftree) false]
    [ else (cond
               [(symbol=? (child-eyes a-ftree) 'blue) true]
               [(blue-eyed-ancestor? (child-father a-ftree)) true]
               [(blue-eyed-ancestor? (child-mother a-ftree)) true]
               [ else false])]))

;; count-persons : family-tree -> number
;; To count the nodes of a family tree
(define (count-persons a-ftree)
  (cond
    [(empty? a-ftree) 0]
    [else (+ 1 (count-persons (child-father a-ftree))
               (count-persons (child-mother a-ftree)))]))

;; count-ages : family-tree number -> number
;; to calculate the total ages of a family-tree
(define (count-ages a-ftree cur-year)
  (cond
    [(empty? a-ftree) 0]
    [else (+ (- cur-year (child-date a-ftree))
             (count-ages (child-father a-ftree) cur-year)
             (count-ages (child-mother a-ftree) cur-year))]))

;; average-age : family-tree number -> number
;; To caluclate the average age of a family-tree
(define (average-age a-ftree cur-year)
  (/ (count-ages a-ftree cur-year) (count-persons a-ftree)))

;; eye-colors : a-ftree -> a-list-of-symbols
;; to extract the eye-colors of all the members of a family tree
;; into a list
(define (eye-colors a-ftree)
  (cond
    [(empty? a-ftree) empty]
    [else (cons (child-eyes a-ftree)
                (append (eye-colors (child-father a-ftree))
                        (eye-colors (child-mother a-ftree))))]))

;; Binary Search Trees

(define-struct node (ssn name left right))

(define a (make-node 15 'd false (make-node 24 'i false false)))
(define b (make-node 15 'd (make-node 87 'h false false) false))

(define t (make-node 63 'a
                     (make-node 29 'b
                                (make-node 15 'c
                                           (make-node 10 'd false false)
                                           (make-node 24 'e false false))
                                false)
                     (make-node 89 'f
                                (make-node 77 'g false false)
                                (make-node 95 'h false
                                           (make-node 99 'i false false)))))

(define u (make-node 63 'a
                     (make-node 29 'b
                                (make-node 15 'c
                                           (make-node 87 'd false false)
                                           (make-node 24 'e false false))
                                false)
                     (make-node 89 'f
                                (make-node 33 'g false false)
                                (make-node 95 'h false
                                           (make-node 99 'i false false)))))

;; contains-bt? node n -> boolean
;; to determine if a binary tree contains a social
(define (contains-bt? bt n)
  (cond
    [(false? bt) false]
    [(= n (node-ssn bt)) true]
    [else (or (contains-bt? (node-right bt) n)
              (contains-bt? (node-left bt) n))]))

;; search-bt : node n -> symbol or boolean
(define (search-bt bt n)
  (cond
    [(false? bt) false]
    [(= n (node-ssn bt)) (node-name bt)]
    [else (or (search-bt (node-right bt) n)
              (search-bt (node-left bt) n))]))

;; in-order : node -> list
;; to produce a list of all the ssn's on a node from left to right
(define (in-order bt)
  (cond
    [(false? bt) empty]
    [else (append (in-order (node-left bt))
                  (list (node-ssn bt))
                  (in-order (node-right bt)))]))


;; search-bst : node n -> symbol
;; to determine whether a node exists on a binary search tree and
;; return its name or false otherwise
(define (search-bst bst n)
  (cond
    [(false? bst) false]
    [(= n (node-ssn bst)) (node-name bst)]
    [else (cond
            [(> n (node-ssn bst)) (search-bst (node-right bst) n)]
            [else (search-bst (node-left bst) n)])]))

;; create-bst : bst n sym -> bst
;; to create a new bst by inserting a node in the correct position
(define (create-bst bst ssn name)
  (cond
    [(false? bst) (make-node ssn name false false)]
    [else
       (cond
         [(< ssn (node-ssn bst))
          (make-node (node-ssn bst) (node-name bst)
                     (create-bst (node-left bst) ssn name) (node-right bst))]
         [(> ssn (node-ssn bst))
          (make-node (node-ssn bst) (node-name bst)
                     (node-left bst) (create-bst (node-right bst) ssn name))])]))

(define sample
  '((99 o)
    (77 l)
    (24 i)
    (10 h)
    (95 g)
    (15 d)
    (89 c)
    (29 b)
    (63 a)))

;; create-bst-from-list : lonn -> bst
;; to create a bst from a list of numbers and names
;; of the form '((99 o) (77 l) (24 i))
(define (create-bst-from-list bst lonn)
  (cond
    [(empty? lonn) bst]
    [else (create-bst-from-list (create-bst bst
                                            (first (first lonn))
                                            (second (first lonn)))
                                (rest lonn))]))

;; Web Pages

;; size : WP -> number
;; to count the number of symbols that occur in a -wp
(define (size a-wp)
  (cond
    [(empty? a-wp) 0]
    [(symbol? (first a-wp)) (+ 1 (size (rest a-wp)))]
    [else (+ (size (first a-wp)) (size (rest a-wp)))]))

;; occurs1 : web-page symbol -> number
;; to count the number  of occurences of symbol on a single webpage
;; ignoring any links
(define (occurs1 a-wp s)
  (cond
    [(empty? a-wp) 0]
    [(symbol? (first a-wp)) (cond
                              [(symbol=? s (first a-wp))
                               (+ 1 (occurs1 (rest a-wp) s))]
                              [else (occurs1 (rest a-wp) s)])]
    [else (occurs1 (rest a-wp) s)]))

(define (occurs2 a-wp s)
  (cond
    [(empty? a-wp) 0]
    [(symbol? (first a-wp)) (cond
                              [(symbol=? s (first a-wp))
                               (+ 1 (occurs2 (rest a-wp) s))]
                              [else (occurs2 (rest a-wp) s)])]
    [else (+ (occurs2 (first a-wp) s) (occurs2 (rest a-wp) s))]))

(define (replace a-wp new old)
  (cond
    [(empty? a-wp) empty]
    [(symbol? (first a-wp)) (cond
                              [(symbol=? old (first a-wp))
                               (cons new (replace (rest a-wp) new old))]
                              [else (cons (first a-wp) (replace (rest a-wp) new old))])]
    [else (cons (replace (first a-wp) new old) (replace (rest a-wp) new old))]))

;; depth : web-page -> number
;; to determine the maximum depth of all the embedded lists
(define (depth a-wp)
  (cond
    [(empty? a-wp) 0]
    [(symbol? (first a-wp)) (depth (rest a-wp))]
    [else (max (+ 1 (depth (first a-wp))) (depth (rest a-wp)))]))

;; Evaluating Scheme

(define-struct add (left right))
(define-struct mul (left right))

; numberic? : exp -> boolean
;; to determine whether a scheme expression is numeric or not
(define (numeric? e)
  (cond
    [(and (symbol? (first e)) (or (symbol=? (first e) '+)
                                  (symbol=? (first e) '*)))
     (and true (numeric? (rest e)))]
    [(number? (first e)) (and true (numeric? (rest e)))]
    [else (and (numeric? (first e)) (numeric? (rest e)))]))

