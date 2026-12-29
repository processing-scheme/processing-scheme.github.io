;; Forces (Gravity and Fluid Resistence) with Vectors
;; by Daniel Shiffman.
;;
;; Demonstration of multiple force acting on bodies (Mover class)
;; Bodies experience gravity continuously
;; Bodies experience fluid resistance when in "water"

(define-record-type liquid (make-liquid-record x y w h c)
  liquid?
  (x liquid-x set-liquid-x!)
  (y liquid-y set-liquid-y!)
  (w liquid-w set-liquid-w!)
  (h liquid-h set-liquid-h!)
  (c liquid-c set-liquid-c!))

; Liquid is a rectangle
; Coefficient of drag
(define (make-liquid x y w h c)
  (let ((self (make-liquid-record 0.0 0.0 0.0 0.0 0.0)))
    (set-liquid-x! self x)
    (set-liquid-y! self y)
    (set-liquid-w! self w)
    (set-liquid-h! self h)
    (set-liquid-c! self c)
    self))

; Is the Mover in the Liquid?
(define (liquid-contains self m)
  (define l (mover-position m))
  (if (and (> (vec-x l) (liquid-x self))
        (< (vec-x l) (+ (liquid-x self) (liquid-w self)))
        (> (vec-y l) (liquid-y self))
        (< (vec-y l) (+ (liquid-y self) (liquid-h self))))
    #t
    #f))

; Calculate drag force
(define (liquid-drag self m)
  ; Magnitude is coefficient * speed squared
  (define speed (mag (mover-velocity m)))
  (define drag-magnitude (* (liquid-c self) speed speed))

  ; Direction is inverse of velocity
  (define drag (copy (mover-velocity m)))
  (mult drag -1)

  ; Scale according to magnitude
  (set-mag drag drag-magnitude)
  drag)

(define (liquid-display self)
  (no-stroke)
  (fill 127)
  (rect (liquid-x self) (liquid-y self) (liquid-w self) (liquid-h self)))
