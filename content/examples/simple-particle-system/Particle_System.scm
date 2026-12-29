; A class to describe a group of Particles
; An ArrayList is used to manage the list of Particles

(define-record-type particle-system (make-particle-system-record particles origin)
  particle-system?
  (particles particle-system-particles set-particle-system-particles!)
  (origin particle-system-origin set-particle-system-origin!))

(define (make-particle-system position)
  (let ((self (make-particle-system-record #f #f)))
    (set-particle-system-origin! self (copy position))
    (set-particle-system-particles! self (list))
    self))

(define (particle-system-add-particle self)
  (set-particle-system-particles! self
                                  (append (particle-system-particles self)
                                          (list (make-particle
                                                  (particle-system-origin self))))))

(define (particle-system-run self)
  (do ((i (- (length (particle-system-particles self)) 1) (- i 1))) ((< i 0))
    (define p (list-ref (particle-system-particles self) i))
    (particle-run p)
    (when (particle-is-dead p)
      (set-particle-system-particles! self
                                      (remove-at (particle-system-particles self) i)))))
