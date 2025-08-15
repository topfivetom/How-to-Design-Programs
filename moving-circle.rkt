;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname moving-circle) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))
;; A circle is a structure: (make-circle center radius color)
;; where center is posn, radius is a number and color is a symbol
(define-struct circle (center radius color))

;; distance: posn posn -> number
;; to measure the distance between two posn
(define (distance p1 p2)
  (sqrt
   (+ (sqr (- (posn-x p1) (posn-x p2))) (sqr (- (posn-y p1) (posn-y p2))))))

;; in-circle? -> circle posn -> boolean
;; to determine whether a point is in a circle
(define (in-circle? a-circle a-posn)
  (cond
    [(< (distance (circle-center a-circle) a-posn) (circle-radius a-circle))
     true]
    [else false]))

;; translate-circle: circle number -> circle
;; to translate a circle by delta in the x coordinate
(define (translate-circle a-circle delta)
  (make-circle (make-posn (+ delta (posn-x (circle-center a-circle)))
                          (posn-y (circle-center a-circle)))
               (circle-radius a-circle)
               (circle-color a-circle)))

;; clear-a-circle: a-circle -> boolean
;; to clear a circle from the canvas
(define (clear-a-circle a-circle)
  (clear-solid-disk (circle-center a-circle)
                    (circle-radius a-circle)
                    (circle-color a-circle)))

;; draw-a-circle: a-circle -> boolean
;; to draw a circle to the canvas
(define (draw-a-circle a-circle)
  (draw-solid-disk (circle-center a-circle)
                   (circle-radius a-circle)
                   (circle-color a-circle)))

;; draw-and-clear-circle: circle -> boolean
;; to draw and clear a circle in place
(define (draw-and-clear-circle a-circle)
  (and (draw-a-circle a-circle)
       (sleep-for-a-while 1)
       (clear-a-circle a-circle)
       ))

;; move-circle : number circle -> circle
;; to draw and clear a circle, translate it by delta pixels
(define (move-circle delta a-circle)
  (cond
    [(draw-and-clear-circle a-circle) (translate-circle a-circle delta)]
    [else a-circle]))

;; rectangle
(define-struct rectangle (ul width height c))
;; ul is the upper-left posn, width & height are numbers and c is a color symbol

;; draw-a-rectangle: retangle -> boolean
;; To draw a rectangle to the canvas
(define (draw-a-rectangle a-rect)
  (draw-solid-rect (rectangle-ul a-rect)
                   (rectangle-width a-rect)
                   (rectangle-height a-rect)
                   (rectangle-c a-rect)))

(define (x-distance a-rect a-posn)
  (- (posn-x a-posn)
     (posn-x (rectangle-ul a-rect))))

(define (y-distance a-rect a-posn)
  (- (posn-y a-posn)
     (posn-y (rectangle-ul a-rect))))

(define (in-rectangle? a-rect a-posn)
  (cond
    [(and
      (and (> 0 (x-distance a-rect a-posn))
           (> (rectangle-width a-rect) (x-distance a-rect a-posn)))
      (and (> 0 (y-distance a-rect a-posn))
           (> (rectangle-height a-rect) (y-distance a-rect a-posn))))
     true]
    [else false]))

(define (translate-rectangle a-rect delta)
  (make-rectangle (make-posn (+ delta (posn-x (rectangle-ul a-rect)))
                             (posn-y (rectangle-ul a-rect)))
                  (rectangle-width a-rect)
                  (rectangle-height a-rect)
                  (rectangle-c a-rect)))


(define (clear-a-rectangle a-rect)
  (clear-solid-rect (rectangle-ul a-rect)
                    (rectangle-width a-rect)
                    (rectangle-height a-rect)
                    (rectangle-c a-rect)))

(define (draw-and-clear-rectangle a-rect)
  (and (draw-a-rectangle a-rect)
       (sleep-for-a-while 1)
       (clear-a-rectangle a-rect)
       ))

(define (move-rectangle delta a-rectangle)
  (cond
    [(draw-and-clear-rectangle a-rectangle)
     (translate-rectangle a-rectangle delta)]
    [else a-rectangle]))
