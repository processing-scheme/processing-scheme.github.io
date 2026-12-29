;; Non-orthogonal Collision with Multiple Ground Segments
;; by Ira Greenberg.
;;
;; Based on Keith Peter's Solution in
;; Foundation Actionscript Animation: Making Things Move!

(import (processing))

(define orb #f)

(define gravity (PVector 0 0.05))
; The ground is an array of "Ground" objects
(define segments 40)
(define ground #f)

(define (setup)
  (size 640 360)
  ; An orb object that will fall and bounce around
  (set! orb (make-orb 50 50 3))

  (set! ground (make-vector segments #f))

  ; Calculate ground peak heights
  (define peak-heights (make-vector (+ segments 1) 0))
  (do ((i 0 (+ i 1))) ((>= i (vector-length peak-heights)))
    (vector-set! peak-heights i (random (- height 40) (- height 30))))

  ;; Float value required for segment width (segs)
  ;; calculations so the ground spans the entire
  ;; display window, regardless of segment number.
  (define segs segments)
  (do ((i 0 (+ i 1))) ((>= i segments))
    (vector-set! ground
                 i
                 (make-ground (* (/ width segs) i)
                              (vector-ref peak-heights i)
                              (* (/ width segs) (+ i 1))
                              (vector-ref peak-heights (+ i 1))))))

(define (draw)
  ; Background
  (no-stroke)
  (fill 0 15)
  (rect 0 0 width height)

  ; Move and display the orb
  (orb-move orb)
  (orb-display orb)
  ; Check walls
  (orb-check-wall-collision orb)

  ; Check against all the ground segments
  (do ((i 0 (+ i 1))) ((>= i segments))
    (orb-check-ground-collision orb (vector-ref ground i)))

  ; Draw ground
  (fill 127)
  (begin-shape)
  (do ((i 0 (+ i 1))) ((>= i segments))
    (vertex (ground-x1 (vector-ref ground i)) (ground-y1 (vector-ref ground i)))
    (vertex (ground-x2 (vector-ref ground i)) (ground-y2 (vector-ref ground i))))
  (vertex (ground-x2 (vector-ref ground (- segments 1))) height)
  (vertex (ground-x1 (vector-ref ground 0)) height)
  (end-shape CLOSE))
