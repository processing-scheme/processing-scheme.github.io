(define-record-type orb (make-orb-record position velocity r damping)
  orb?
  (position orb-position set-orb-position!)
  (velocity orb-velocity set-orb-velocity!)
  (r orb-r set-orb-r!)
  (damping orb-damping set-orb-damping!))

; Orb has positio and velocity
; A damping of 80% slows it down when it hits the ground
(define (make-orb x y r)
  (let ((self (make-orb-record #f #f 0.0 0.0)))
    (set-orb-damping! self 0.8)
    (set-orb-position! self (PVector x y))
    (set-orb-velocity! self (PVector 0.5 0))
    (set-orb-r! self r)
    self))

(define (orb-move self)
  ; Move orb
  (add (orb-velocity self) gravity)
  (add (orb-position self) (orb-velocity self)))

(define (orb-display self)
  ; Draw orb
  (no-stroke)
  (fill 200)
  (ellipse (vec-x (orb-position self))
           (vec-y (orb-position self))
           (* (orb-r self) 2)
           (* (orb-r self) 2)))

; Check boundaries of window
(define (orb-check-wall-collision self)
  (cond
    ((> (vec-x (orb-position self)) (- width (orb-r self)))
     (set-vec-x! (orb-position self) (- width (orb-r self)))
     (set-vec-x! (orb-velocity self)
                 (* (vec-x (orb-velocity self)) (- (orb-damping self)))))
    ((< (vec-x (orb-position self)) (orb-r self))
     (set-vec-x! (orb-position self) (orb-r self))
     (set-vec-x! (orb-velocity self)
                 (* (vec-x (orb-velocity self)) (- (orb-damping self)))))))

(define (orb-check-ground-collision self ground-segment)
  ; Get difference between orb and ground
  (define delta-x (- (vec-x (orb-position self)) (ground-x ground-segment)))
  (define delta-y (- (vec-y (orb-position self)) (ground-y ground-segment)))

  ; Precalculate trig values
  (define cosine (cos (ground-rot ground-segment)))
  (define sine (sin (ground-rot ground-segment)))

  ;; Rotate ground and velocity to allow
  ;; orthogonal collision calculations
  (define ground-x-temp (+ (* cosine delta-x) (* sine delta-y)))
  (define ground-y-temp (- (* cosine delta-y) (* sine delta-x)))
  (define velocity-x-temp
    (+ (* cosine (vec-x (orb-velocity self))) (* sine (vec-y (orb-velocity self)))))
  (define velocity-y-temp
    (- (* cosine (vec-y (orb-velocity self))) (* sine (vec-x (orb-velocity self)))))

  ;; Ground collision - check for surface
  ;; collision and also that orb is within
  ;; left/rights bounds of ground segment
  (when (and (> ground-y-temp (- (orb-r self)))
        (> (vec-x (orb-position self)) (ground-x1 ground-segment))
        (< (vec-x (orb-position self)) (ground-x2 ground-segment)))
    ; keep orb from going into ground
    (set! ground-y-temp (- (orb-r self)))
    ; bounce and slow down orb
    (set! velocity-y-temp (* velocity-y-temp -1.0))
    (set! velocity-y-temp (* velocity-y-temp (orb-damping self))))

  ; Reset ground, velocity and orb
  (set! delta-x (- (* cosine ground-x-temp) (* sine ground-y-temp)))
  (set! delta-y (+ (* cosine ground-y-temp) (* sine ground-x-temp)))
  (set-vec-x! (orb-velocity self)
              (- (* cosine velocity-x-temp) (* sine velocity-y-temp)))
  (set-vec-y! (orb-velocity self)
              (+ (* cosine velocity-y-temp) (* sine velocity-x-temp)))
  (set-vec-x! (orb-position self) (+ (ground-x ground-segment) delta-x))
  (set-vec-y! (orb-position self) (+ (ground-y ground-segment) delta-y)))
