(load "ad-libitum/test-runner.ss")

(import (ad-libitum envelope))

(define (max-step v)
  (fold-ec 0.0 (: i 1 (vector-length v))
           (abs (- (vector-ref v i) (vector-ref v (- i 1))))
           max))

(test-group
 "envelope"

 (let ([env (adsr (constant 0.0) (constant 10.0)
                  (constant 1.0) (constant 1.0) (constant 0.5) (constant 1.0))])
   (test-approximate "before start" 0.0 (env -1.0 0) 1e-12)
   (test-approximate "attack" 0.5 (env 0.5 0) 1e-12)
   (test-approximate "decay" 0.75 (env 1.5 0) 1e-12)
   (test-approximate "sustain" 0.5 (env 5.0 0) 1e-12)
   (test-approximate "release" 0.25 (env 10.5 0) 1e-12)
   (test-approximate "after release" 0.0 (env 12.0 0) 1e-12))

 ;; note off at 0.1s, in the middle of 1s attack
 (let ([env (adsr (constant 0.0) (constant 0.1)
                  (constant 1.0) (constant 0.2) (constant 0.8) (constant 1.0))])
   (test-approximate "release starts from current level" 0.1 (env 0.1 0) 1e-12)
   (test-assert "early release has no click"
     (< (max-step (render env 66150)) 1e-3)))

 (let ([at-half (lambda (make-transition)
                  (let ([t (make-transition (constant 1.0) (constant 1.0))])
                    (t 0.0 0)
                    (t 0.5 0)))])
   (test-approximate "linear transition" 0.5 (at-half linear-transition) 1e-12)
   (test-approximate "quadratic transition" 0.25 (at-half quadratic-transition) 1e-12)
   (test-approximate "quartic transition" 0.0625 (at-half quartic-transition) 1e-12)))

(finish-tests)
