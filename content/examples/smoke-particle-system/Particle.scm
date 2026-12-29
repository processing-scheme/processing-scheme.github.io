; A simple Particle class, renders the particle as an image

(define-record-type particle (make-particle-record loc vel acc lifespan img)
  particle?
  (loc particle-loc set-particle-loc!)
  (vel particle-vel set-particle-vel!)
  (acc particle-acc set-particle-acc!)
  (lifespan particle-lifespan set-particle-lifespan!)
  (img particle-img set-particle-img!))

(define (make-particle l img)
  (let ((self (make-particle-record #f #f #f 0.0 #f)))
    (set-particle-acc! self (PVector 0 0))
    (define vx (* (random-gaussian) 0.3))
    (define vy (- (* (random-gaussian) 0.3) 1.0))
    (set-particle-vel! self (PVector vx vy))
    (set-particle-loc! self (copy l))
    (set-particle-lifespan! self 100.0)
    (set-particle-img! self img)
    self))

(define (particle-run self)
  (particle-update self)
  (particle-render self))

; Method to apply a force vector to the Particle object
; Note we are ignoring "mass" here
(define (particle-apply-force self f) (add (particle-acc self) f))

; Method to update position
(define (particle-update self)
  (add (particle-vel self) (particle-acc self))
  (add (particle-loc self) (particle-vel self))
  (set-particle-lifespan! self (- (particle-lifespan self) 2.5))
  ; clear Acceleration
  (mult (particle-acc self) 0))

; Method to display
(define (particle-render self)
  (image-mode CENTER)
  (tint 255 (particle-lifespan self))
  (image (particle-img self) (vec-x (particle-loc self)) (vec-y (particle-loc self)))
  ; Drawing a circle instead
  ; fill(255,lifespan);
  ; noStroke();
  ; ellipse(loc.x,loc.y,img.width,img.height);
  )

; Is the particle still useful?
(define (particle-is-dead self) (if (<= (particle-lifespan self) 0.0) #t #f))
