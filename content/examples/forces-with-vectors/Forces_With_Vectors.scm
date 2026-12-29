;; Forces (Gravity and Fluid Resistence) with Vectors
;; by Daniel Shiffman.
;;
;; Demonstration of multiple forces acting on bodies.
;; Bodies experience gravity continuously and fluid
;; resistance when in "water".

(import (processing))

; Five moving bodies
(define movers (make-vector 10 #f))

; Liquid
(define liquid #f)

(define (setup)
  (size 640 360)
  (reset)
  ; Create liquid object
  (set! liquid (make-liquid 0 (/ height 2) width (/ height 2) 0.1)))

(define (draw)
  (background 0)

  ; Draw water
  (liquid-display liquid)

  (vector-for-each (lambda (mover)
                     ; Is the Mover in the liquid?
                     (when (liquid-contains liquid mover)
                       ; Calculate drag force
                       (define drag (liquid-drag liquid mover))
                       ; Apply drag force to Mover
                       (mover-apply-force mover drag))

                     ; Gravity is scaled by mass here!
                     (define gravity (PVector 0 (* 0.1 (mover-mass mover))))
                     ; Apply gravity
                     (mover-apply-force mover gravity)

                     ; Update and display
                     (mover-update mover)
                     (mover-display mover)
                     (mover-check-edges mover))
                   movers)

  (fill 255)
  (text "click mouse to reset" 10 30))

(define (mouse-pressed) (reset))

; Restart all the Mover objects randomly
(define (reset)
  (do ((i 0 (+ i 1))) ((>= i (vector-length movers)))
    (vector-set! movers i (make-mover (random 0.5 3) (+ 40 (* i 70)) 0))))
