;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname htdp) (read-case-sensitive #t) (teachpacks ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "guess.rkt" "teachpack" "htdp") (lib "master.rkt" "teachpack" "htdp") (lib "draw.rkt" "teachpack" "htdp")) #f)))
;; profit: number -> number
;; to compute the profit as the difference between revenue and costs
;; at some given ticket-rpice
(define (profit ticket-price)
  (- (revenue ticket-price) (cost ticket-price)))


(define (revenue ticket-price)
  (* (attendees ticket-price) ticket-price))

;; cost : number -> number
;; to compute the costs, given ticket-price
(define (cost ticket-price)
  (* cost-per-attendee (attendees ticket-price)))

;; attendees : number -> number
;; to compute the number of attendees, given ticket-price
(define (attendees ticket-price)
  (+ base-sales
     (* sales-bump-ratio (- base-ticket-price ticket-price ))))

(define cost-per-attendee 1.50)
(define sales-bump-ratio (/ 15 .10))
(define base-sales 120)
(define base-ticket-price 5)

(define (inches->cm inches)
  (* 2.54 inches))

(define (feet->inches feet)
  (* 12 feet))

(define (yards->feet yards)
  (* 3 yards))

(define (rods->yards rods)
  (* 5.5 rods))

(define (furlongs->rods furlongs)
  (* 40 furlongs))

(define (miles->furlongs miles)
  (* 8 miles))

(define (feet->cm feet)
  (inches->cm (feet->inches feet)))

(define (yards->cm yards)
  (feet->cm (yards->feet yards)))

(define (rods->inches rods)
  (feet->inches (yards->feet (rods->yards rods))))

(define (miles->feet miles)
  (yards->feet (rods->yards (furlongs->rods (miles->furlongs miles)))))

(define (area-circle r)
  (* pi pi r))

(define (circum-circle r)
  (* 2 pi r))

(define (volume-cylinder r h)
  (* (area-circle r) h))

(define (area-cylinder r h)
  (+ (* h (circum-circle r)) (* 2 (area-circle r))))

(define (area-pipe-top r h th)
  (* 2 (- (area-circle (+ r th)) (area-circle r))))

(define (area-pipe-sides r h th)
  (+ (* h (circum-circle r))
     (* h (circum-circle (+ r th)))))

(define (area-pipe r h th)
  (+ (area-pipe-top r h th) (area-pipe-sides r h th)))

(define (speed g t)
  (* g t))

(define (height g t)
  (* .5 (speed g t) t))

(define (Fahrenheit->Celsius f)
  (* (/ 5 9) (- f 32)))

(define (Celsius->Fahrenheit c)
  (+ 32 (* (/ 9 5) c)))

(define (I f)
  (Celsius->Fahrenheit (Fahrenheit->Celsius f)))

(define (eq-1 n)
  (= 62 (+ 2 (* n 4 ))))

(define n 500)

(define (interest deposit)
  (cond
    [(<= deposit 1000) (* deposit 0.040)]
    [(<= deposit 5000) (* deposit 0.045)]
    [(> deposit 5000) (* deposit 0.050)]))

(define (tax gross-pay)
  (cond
    [(<= gross-pay 240) 0]
    [(<= gross-pay 480) .15]
    [(> gross-pay 480) .28]))

(define (hourly-pay hours)
  (* 12 hours))

(define (netpay hours)
  (- (hourly-pay hours) (tax (hourly-pay hours))))

;(define (pay-back amount)
;  (cond
;    [(<= amount 500) (* amount .25 1/100)]
;    [(<= amount 1500) (* amount )]
;    [(<= amount 2500) ...]
;    [(> amount 2500) ...]
;    ))

;; Tells how many solutions given coeffs of quadratic equation
(define (how-many a b c)
  (cond
    [(> (* b b) (* 4 a c)) 2]
    [(= (* b b) (* 4 a c)) 1]
    [(< (* b b) (* 4 a c)) 0]))

(define (check-guess guess target)
  (cond
    [(< guess target) 'TooSmall]
    [(= guess target) 'Perfect]
    [(> guess target) 'TooLarge]))

(define (digits->number a b c)
  (+ (* 100 c) (* 10 b) a))

(define (check-guess3 a b c target)
  (check-guess (digits->number a b c) target))

(define (what-kind a b c)
  (cond
    [(= 0 a) 'degenerate]
    [(> (* b b) (* 4 a c)) 'two]
    [(= (* b b) (* 4 a c)) 'one]
    [(< (* b b) (* 4 a c)) 'none]))

(define (check-color t1 t2 g1 g2)
  (cond
    [(and (symbol=? t1 g1) (symbol=? t2 g2)) 'Perfect]
    [(or (symbol=? t1 g1) (symbol=? t2 g2)) 'OneColorAtCorrectPosition]
    [(or (symbol=? t1 g2) (symbol=? t2 g1)) 'OneColorOccurs]
    [else 'NothingCorrect]))

(define (distance-to-0 a-posn)
  (sqrt
     (+ (sqr (posn-x a-posn))
        (sqr (posn-y a-posn)))))
