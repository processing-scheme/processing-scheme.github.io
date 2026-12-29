;; Multiple Particle Systems
;; by Daniel Shiffman.
;;
;; Click the mouse to generate a burst of particles
;; at mouse position.
;;
;; Each burst is one instance of a particle system
;; with Particles and CrazyParticles (a subclass of Particle).
;; Note use of Inheritance and Polymorphism.

(import (processing))

; the list without its i-th item
(define (remove-at xs i)
  (concat (subset xs 0 i) (subset xs (+ i 1))))

(define systems #f)

(define (setup) (size 640 360) (set! systems (list)))

(define (draw)
  (background 0)
  (for-each (lambda (ps) (particle-system-run ps) (particle-system-add-particle0 ps))
            systems)
  (when (null? systems)
    (fill 255)
    (text-align CENTER)
    (text "click mouse to add particle systems" (/ width 2) (/ height 2))))

(define (mouse-pressed)
  (set! systems
        (append systems (list (make-particle-system 1 (PVector mouse-x mouse-y))))))
