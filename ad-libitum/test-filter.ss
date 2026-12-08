(load "ad-libitum/test-runner.ss")

(import (prefix (ad-libitum filter) filter:))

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

(finish-tests)
