;; Flocking
;; by Daniel Shiffman.
;;
;; An implementation of Craig Reynold's Boids program to simulate
;; the flocking behavior of birds. Each boid steers itself based on
;; rules of avoidance, alignment, and coherence.
;;
;; Click the mouse to add a new boid.

(import (processing))

(define flock #f)

(define (setup)
  (size 640 360)
  (set! flock (make-flock))
  ; Add an initial set of boids into the system
  (do ((i 0 (+ i 1))) ((>= i 150))
    (flock-add-boid flock (make-boid (/ width 2) (/ height 2)))))

(define (draw) (background 50) (flock-run flock))

; Add a new boid into the System
(define (mouse-pressed) (flock-add-boid flock (make-boid mouse-x mouse-y)))
