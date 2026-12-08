(load "ad-libitum/test-runner.ss")

(import (ad-libitum oscillator))

;; phases 0.999 and 0.001 are close
(define (phase-distance a b)
  (let ([d (abs (- a b))])
    (min d (- 1.0 d))))

(test-group
 "oscillator"

 (test-approximate "static phasor" 0.75 ((phasor 1.0 0.25) 0.5 0) 1e-12)
 (test-approximate "static phasor wraps" 0.5 ((phasor 2.0) 0.75 0) 1e-12)

 (test-approximate "dynamic phasor follows static" 0.0
   (vector-max-difference phase-distance
                          (render (phasor (constant 441.0)) 1000)
                          (render (phasor 441.0) 1000))
   1e-9)

 (test-approximate "shared dynamic phasor doesn't run faster" 0.0
   (vector-max-difference phase-distance
                          (render (let ([p (phasor (constant 441.0))])
                                    (~< (<~ p) (<~ p)))
                                  1000)
                          (render (phasor 441.0) 1000))
   1e-9)

 (test-approximate "numeric frequency with signal phase" 0.25
   ((phasor 1.0 (constant 0.25)) 0.0 0)
   1e-12)

 (test-approximate "signal frequency with numeric phase" 0.25
   ((phasor (constant 1.0) 0.25) 0.0 0)
   1e-12)

 (test-equal "pulse/// with numeric frequency" 1.0
   ((pulse/// (constant 0.5) 440.0) 0.0 0))

 (test-approximate "sine/// with signal phase" 1.0
   ((sine/// 440.0 (constant 0.25)) 0.0 0)
   1e-12)

 (test-approximate "sampler plays unrolled table" 0.0
   (vector-max-difference difference
                          (render (sampler/// (unroll (sine/// 441.0) 441.0) 441.0) 300)
                          (render (sine/// 441.0) 300))
   1e-6))

(finish-tests)
