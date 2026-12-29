;; Simple Particle System
;; by Daniel Shiffman.
;;
;; Particles are generated each cycle through draw(),
;; fall with gravity, and fade out over time.
;; A ParticleSystem object manages a variable size (ArrayList)
;; list of particles.

(import (processing))

; the list without its i-th item
(define (remove-at xs i)
  (concat (subset xs 0 i) (subset xs (+ i 1))))

(define ps #f)

(define (setup)
  (size 640 360)
  (set! ps (make-particle-system (PVector (/ width 2) 50))))

(define (draw)
  (background 0)
  (particle-system-add-particle ps)
  (particle-system-run ps))
