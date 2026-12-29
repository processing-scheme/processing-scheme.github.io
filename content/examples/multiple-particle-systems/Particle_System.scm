; An ArrayList is used to manage the list of Particles

(define-record-type particle-system (make-particle-system-record particles origin)
  particle-system?
  (particles particle-system-particles set-particle-system-particles!)
  (origin particle-system-origin set-particle-system-origin!))

; An arraylist for all the particles
; An origin point for where particles are birthed
(define (make-particle-system num v)
  (let ((self (make-particle-system-record #f #f)))
    (set-particle-system-particles! self (list))  ; Initialize the arraylist
    (set-particle-system-origin! self (copy v))  ; Store the origin point
    (do ((i 0 (+ i 1))) ((>= i num))
      ; Add "num" amount of particles to the arraylist
      (set-particle-system-particles! self
                                      (append (particle-system-particles self)
                                              (list (make-particle
                                                      (particle-system-origin self))))))
    self))

(define (particle-system-run self)
  ; Cycle through the ArrayList backwards, because we are deleting while iterating
  (do ((i (- (length (particle-system-particles self)) 1) (- i 1))) ((< i 0))
    (define p (list-ref (particle-system-particles self) i))
    (particle-run p)
    (when (particle-is-dead p)
      (set-particle-system-particles! self
                                      (remove-at (particle-system-particles self) i)))))

(define (particle-system-add-particle0 self)
  (define p #f)
  ; Add either a Particle or CrazyParticle to the system
  (if (= (int (random 0 2)) 0)
    (set! p (make-particle (particle-system-origin self)))
    (set! p (make-crazy-particle (particle-system-origin self))))
  (set-particle-system-particles! self
                                  (append (particle-system-particles self) (list p))))

(define (particle-system-add-particle self p)
  (set-particle-system-particles! self
                                  (append (particle-system-particles self) (list p))))

; A method to test if the particle system still has particles
(define (particle-system-dead self) (null? (particle-system-particles self)))
