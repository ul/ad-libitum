(load "ad-libitum/test-runner.ss")

(import (prefix (ad-libitum filter) filter:)
        (prefix (ad-libitum control) ctrl:))

(test-group
 "filter"

 ;; exact delay value used to raise in flonum->fixnum
 (let* ([impulse (~< (if (= time 0.0) 1.0 0.0))]
        [echo (filter:echo (constant (/ 10 *sample-rate*)) (constant 0.5) impulse)]
        [out (render echo 25)])
   (test-approximate "echo dry signal" 1.0 (vector-ref out 0) 1e-12)
   (test-approximate "echo silence between repeats" 0.0 (vector-ref out 5) 1e-12)
   (test-approximate "echo first repeat" 0.5 (vector-ref out 10) 1e-12)
   (test-approximate "echo second repeat" 0.25 (vector-ref out 20) 1e-12))

 (test-approximate "echo delay is clamped to line" 1.0
   ((filter:echo (constant 100.0) (constant 0.5) unit) 0.0 0)
   1e-12)

 (let ([out (render (filter:lpf (constant 100.0) unit) 44100)])
   (test-approximate "lpf passes DC" 1.0 (vector-ref out 44099) 1e-6))

 (let ([out (render (filter:hpf (constant 100.0) unit) 44100)])
   (test-approximate "hpf blocks DC" 0.0 (vector-ref out 44099) 1e-6))

 ;; exact zero feedback makes (* feedback y) exact
 (test-approximate "echo with exact feedback" 1.0
   ((filter:echo (constant 0.1) (constant 0) unit) 0.0 0)
   1e-12)

 ;; cached biquad coefficients must match per-sample computation,
 ;; both for static and for modulated cutoff
 (let ()
   (define (reference-lpf Q frequency x n)
     (let ([out (make-vector n 0.0)])
       (let loop ([i 0] [x-1 0.0] [x-2 0.0] [y-1 0.0] [y-2 0.0])
         (if (= i n)
             out
             (let* ([t (/ (inexact i) *sample-rate*)]
                    [x (x t 0)]
                    [ω (* (frequency t 0) *sample-angular-period*)]
                    [α (/ (sin ω) (* 2.0 (Q t 0)))]
                    [b0 (* 0.5 (- 1.0 (cos ω)))]
                    [b1 (- 1.0 (cos ω))]
                    [a0 (+ 1.0 α)]
                    [a1 (* -2.0 (cos ω))]
                    [a2 (- 1.0 α)]
                    [y (/ (- (+ (* b0 x) (* b1 x-1) (* b0 x-2))
                             (* a1 y-1) (* a2 y-2))
                          a0)])
               (vector-set! out i y)
               (loop (+ i 1) x x-1 y y-1))))))
   (define x (~< (sin (* 2π 1000.0 time))))
   (define static (constant 800.0))
   (define sweep (~< (+ 800.0 (* 400.0 (sin (* 2π 5.0 time))))))
   (test-approximate "biquad lpf, static cutoff" 0.0
     (vector-max-difference difference
                            (render (filter:biquad-lpf (constant 2.0) static x) 4410)
                            (reference-lpf (constant 2.0) static x 4410))
     1e-9)
   (test-approximate "biquad lpf, modulated cutoff" 0.0
     (vector-max-difference difference
                            (render (filter:biquad-lpf (constant 2.0) sweep x) 4410)
                            (reference-lpf (constant 2.0) sweep x 4410))
     1e-9)))

(test-group
 "shared stateful signals"

 (define x (~< (if (< (mod time 0.01) 0.005) 1.0 -1.0)))

 ;; `make' builds a fresh instance on every call, so one instance used
 ;; twice could be compared with another one used once and doubled
 (define (shared-vs-doubled make)
   (let ([f (make)] [g (make)])
     (vector-max-difference difference
                            (render (+~ f f) 2000)
                            (render (*~ g (constant 2.0)) 2000))))

 (for-each
  (λ (name make)
    (test-approximate name 0.0 (shared-vs-doubled make) 1e-12))
  '("shared lpf" "shared hpf" "shared biquad-lpf" "shared biquad-hpf" "shared echo")
  (list (λ () (filter:lpf (constant 200.0) x))
        (λ () (filter:hpf (constant 200.0) x))
        (λ () (filter:biquad-lpf (constant 2.0) (constant 800.0) x))
        (λ () (filter:biquad-hpf (constant 2.0) (constant 800.0) x))
        (λ () (filter:echo (constant 0.003) (constant 0.5) x))))

 ;; window passes samples through, its state is the recorded window
 (let-values ([(shared shared-windows) (ctrl:window 0.01 x)]
              [(single single-windows) (ctrl:window 0.01 x)])
   (render (+~ shared shared) 2000)
   (render single 2000)
   (test-equal "shared window records every sample once"
               (vector-ref (single-windows) 0)
               (vector-ref (shared-windows) 0)))

 (let* ([calls 0]
        [s (cached (~< (set! calls (+ calls 1)) time))])
   (s 0.5 0) (s 0.5 0) (s 0.5 1) (s 0.5 1) (s 0.6 0)
   (test-equal "cached calls signal once per time and channel" 3 calls)
   (test-approximate "cached keeps the last sample per channel" 0.5 (s 0.5 1) 1e-12)
   (test-equal "cached reused the sample" 3 calls)))

(finish-tests)
