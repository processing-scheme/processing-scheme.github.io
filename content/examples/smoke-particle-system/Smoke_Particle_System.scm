;; Smoke Particle System
;; by Daniel Shiffman.
;;
;; A basic smoke effect using a particle system. Each particle
;; is rendered as an alpha masked image.

(import (processing))

; the list without its i-th item
(define (remove-at xs i)
  (concat (subset xs 0 i) (subset xs (+ i 1))))

(define ps #f)

(define (setup)
  (size 640 360)
  (define img (load-image "texture.png"))
  (set! ps (make-particle-system 0 (PVector (/ width 2) (- height 60)) img)))

(define (draw)
  (background 0)

  ; Calculate a "wind" force based on mouse horizontal position
  (define dx (map mouse-x 0 width -0.2 0.2))
  (define wind (PVector dx 0))
  (particle-system-apply-force ps wind)
  (particle-system-run ps)
  (do ((i 0 (+ i 1))) ((>= i 2))
    (particle-system-add-particle ps))

  ; Draw an arrow representing the wind force
  (draw-vector wind (PVector (/ width 2) 50 0) 500))

; Renders a vector object 'v' as an arrow and a position 'loc'
(define (draw-vector v loc scayl)
  (push-matrix)
  (define arrowsize 4)
  ; Translate to position to render vector
  (translate (vec-x loc) (vec-y loc))
  (stroke 255)
  ; Call vector heading function to get direction (note that pointing up is a heading of 0) and rotate
  (rotate (heading v))
  ; Calculate length of vector & scale it to be bigger or smaller if necessary
  (define len (* (mag v) scayl))
  ; Draw three lines to make an arrow (draw pointing up since we've rotate to the proper direction)
  (line 0 0 len 0)
  (line len 0 (- len arrowsize) (/ arrowsize 2))
  (line len 0 (- len arrowsize) (/ (- arrowsize) 2))
  (pop-matrix))
