;; Circle Collision with Swapping Velocities
;; by Ira Greenberg.
;;
;; Based on Keith Peter's Solution in
;; Foundation Actionscript Animation: Making Things Move!

(import (processing))

(define balls #f)

(define (setup)
  (size 640 360)
  (set! balls (vector (make-ball 100 400 20) (make-ball 700 400 80))))

(define (draw)
  (background 51)

  (vector-for-each (lambda (b)
                     (ball-update b)
                     (ball-display b)
                     (ball-check-boundary-collision b))
                   balls)

  (ball-check-collision (vector-ref balls 0) (vector-ref balls 1)))
