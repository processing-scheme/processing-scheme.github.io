; A simple Particle class

(define-record-type particle (make-particle-record position velocity acceleration lifespan)
  particle?
  (position particle-position set-particle-position!)
  (velocity particle-velocity set-particle-velocity!)
  (acceleration particle-acceleration set-particle-acceleration!)
  (lifespan particle-lifespan set-particle-lifespan!))

(define (make-particle l)
  (let ((self (make-particle-record #f #f #f 0.0)))
    (set-particle-acceleration! self (PVector 0 0.05))
    (set-particle-velocity! self (PVector (random -1 1) (random -2 0)))
    (set-particle-position! self (copy l))
    (set-particle-lifespan! self 255.0)
    self))

(define (particle-run self)
  (particle-update self)
  (particle-display self))

; Method to update position
(define (particle-update self)
  (add (particle-velocity self) (particle-acceleration self))
  (add (particle-position self) (particle-velocity self))
  (set-particle-lifespan! self (- (particle-lifespan self) 1.0)))

; Method to display
(define (particle-display self)
  (stroke 255 (particle-lifespan self))
  (fill 255 (particle-lifespan self))
  (ellipse (vec-x (particle-position self)) (vec-y (particle-position self)) 8 8))

; Is the particle still useful?
(define (particle-is-dead self) (if (< (particle-lifespan self) 0.0) #t #f))
