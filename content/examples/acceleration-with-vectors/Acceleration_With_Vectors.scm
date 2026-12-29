;; Acceleration with Vectors
;; by Daniel Shiffman.
;;
;; Demonstration of the basics of motion with vector.
;; A "Mover" object stores location, velocity, and
;; acceleration as vectors. The motion is controlled by
;; affecting the acceleration (in this case towards the mouse).

(import (processing))

; A Mover object
(define mover #f)

(define (setup) (size 640 360) (set! mover (make-mover)))

(define (draw)
  (background 0)

  ; Update the location
  (mover-update mover)
  ; Display the Mover
  (mover-display mover))
