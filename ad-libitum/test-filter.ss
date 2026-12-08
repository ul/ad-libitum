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
   (test-approximate "hpf blocks DC" 0.0 (vector-ref out 44099) 1e-6)))

(finish-tests)
