; A subclass of Particle

(define-record-type crazy-particle (make-crazy-particle-record position velocity acceleration lifespan theta)
  crazy-particle?
  (position crazy-particle-position set-crazy-particle-position!)
  (velocity crazy-particle-velocity set-crazy-particle-velocity!)
  (acceleration crazy-particle-acceleration set-crazy-particle-acceleration!)
  (lifespan crazy-particle-lifespan set-crazy-particle-lifespan!)
  (theta crazy-particle-theta set-crazy-particle-theta!))

; Just adding one new variable to a CrazyParticle
; It inherits all other fields from "Particle", and we don't have to retype them!
; The CrazyParticle constructor can call the parent class (super class) constructor
(define (make-crazy-particle l)
  (let ((self (make-crazy-particle-record #f #f #f 0.0 0.0)))
    (define base (make-particle l))
    (set-crazy-particle-position! self (particle-position base))
    (set-crazy-particle-velocity! self (particle-velocity base))
    (set-crazy-particle-acceleration! self (particle-acceleration base))
    (set-crazy-particle-lifespan! self (particle-lifespan base))
    ; "super" means do everything from the constructor in Particle

    ; One more line of code to deal with the new variable, theta
    (set-crazy-particle-theta! self 0.0)
    self))

; Notice we don't have the method run() here; it is inherited from Particle
; This update() method overrides the parent class update() method
(define (crazy-particle-update self)
  (particle-update self)
  ; Increment rotation based on horizontal velocity
  (define theta-vel
    (/ (* (vec-x (particle-velocity self)) (mag (particle-velocity self))) 10.0))
  (set-crazy-particle-theta! self (+ (crazy-particle-theta self) theta-vel)))

; This display() method overrides the parent class display() method
(define (crazy-particle-display self)
  ; Render the ellipse just like in a regular particle
  (particle-display self)
  ; Then add a rotating line
  (push-matrix)
  (translate (vec-x (particle-position self)) (vec-y (particle-position self)))
  (rotate (crazy-particle-theta self))
  (stroke 255 (particle-lifespan self))
  (line 0 0 25 0)
  (pop-matrix))
