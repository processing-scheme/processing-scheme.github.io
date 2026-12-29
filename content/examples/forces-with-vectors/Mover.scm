;; Forces (Gravity and Fluid Resistence) with Vectors
;; by Daniel Shiffman.
;;
;; Demonstration of multiple force acting on bodies (Mover class)
;; Bodies experience gravity continuously
;; Bodies experience fluid resistance when in "water"

(define-record-type mover (make-mover-record position velocity acceleration mass)
  mover?
  (position mover-position set-mover-position!)
  (velocity mover-velocity set-mover-velocity!)
  (acceleration mover-acceleration set-mover-acceleration!)
  (mass mover-mass set-mover-mass!))

; position, velocity, and acceleration
; Mass is tied to size
(define (make-mover m x y)
  (let ((self (make-mover-record #f #f #f 0.0)))
    (set-mover-mass! self m)
    (set-mover-position! self (PVector x y))
    (set-mover-velocity! self (PVector 0 0))
    (set-mover-acceleration! self (PVector 0 0))
    self))

; Newton's 2nd law: F = M * A
; or A = F / M
(define (mover-apply-force self force)
  ; Divide by mass
  (define f (div (copy force) (mover-mass self)))
  ; Accumulate all forces in acceleration
  (add (mover-acceleration self) f))

(define (mover-update self)
  ; Velocity changes according to acceleration
  (add (mover-velocity self) (mover-acceleration self))
  ; position changes by velocity
  (add (mover-position self) (mover-velocity self))
  ; We must clear acceleration each frame
  (mult (mover-acceleration self) 0))

; Draw Mover
(define (mover-display self)
  (stroke 255)
  (stroke-weight 2)
  (fill 255 200)
  (ellipse (vec-x (mover-position self))
           (vec-y (mover-position self))
           (* (mover-mass self) 16)
           (* (mover-mass self) 16)))

; Bounce off bottom of window
(define (mover-check-edges self)
  (when (> (vec-y (mover-position self)) height)
    (set-vec-y! (mover-velocity self) (* (vec-y (mover-velocity self)) -0.9))  ; A little dampening when hitting the bottom
    (set-vec-y! (mover-position self) height)))
