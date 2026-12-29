; The Flock (a list of Boid objects)

(define-record-type flock (make-flock-record boids)
  flock?
  (boids flock-boids set-flock-boids!))

; An ArrayList for all the boids
(define (make-flock)
  (let ((self (make-flock-record #f)))
    (set-flock-boids! self (list))  ; Initialize the ArrayList
    self))

(define (flock-run self)
  (for-each (lambda (b)
              ; Passing the entire list of boids to each boid individually
              (boid-run b (flock-boids self)))
            (flock-boids self)))

(define (flock-add-boid self b)
  (set-flock-boids! self (append (flock-boids self) (list b))))
