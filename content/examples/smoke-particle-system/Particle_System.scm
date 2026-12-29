; A class to describe a group of Particles
; An ArrayList is used to manage the list of Particles

(define-record-type particle-system (make-particle-system-record particles origin img)
  particle-system?
  (particles particle-system-particles set-particle-system-particles!)
  (origin particle-system-origin set-particle-system-origin!)
  (img particle-system-img set-particle-system-img!))

; An arraylist for all the particles
; An origin point for where particles are birthed
(define (make-particle-system num v img)
  (let ((self (make-particle-system-record #f #f #f)))
    (set-particle-system-particles! self (list))  ; Initialize the arraylist
    (set-particle-system-origin! self (copy v))  ; Store the origin point
    (set-particle-system-img! self img)
    (do ((i 0 (+ i 1))) ((>= i num))
      ; Add "num" amount of particles to the arraylist
      (set-particle-system-particles! self
                                      (append (particle-system-particles self)
                                              (list (make-particle
                                                      (particle-system-origin self)
                                                      (particle-system-img self))))))
    self))

(define (particle-system-run self)
  (do ((i (- (length (particle-system-particles self)) 1) (- i 1))) ((< i 0))
    (define p (list-ref (particle-system-particles self) i))
    (particle-run p)
    (when (particle-is-dead p)
      (set-particle-system-particles! self
                                      (remove-at (particle-system-particles self) i)))))

; Method to add a force vector to all particles currently in the system
(define (particle-system-apply-force self dir)
  ; Enhanced loop!!!
  (for-each (lambda (p) (particle-apply-force p dir)) (particle-system-particles self)))

(define (particle-system-add-particle self)
  (set-particle-system-particles! self
                                  (append (particle-system-particles self)
                                          (list (make-particle
                                                  (particle-system-origin self)
                                                  (particle-system-img self))))))
