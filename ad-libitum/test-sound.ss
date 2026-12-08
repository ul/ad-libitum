(load "ad-libitum/test-runner.ss")

(import (prefix (ad-libitum sound) sound:))

(define (sample-of value)
  (sound:set-dsp! (λ (time channel) value))
  (sound:write-callback 0.0 0))

(test-group
 "sound"
 (test-eqv "flonum passes" 0.5 (sample-of 0.5))
 (test-eqv "exact integer is converted" 1.0 (sample-of 1))
 (test-eqv "exact rational is converted" 0.5 (sample-of 1/2))
 (test-eqv "clipped from above" 1.0 (sample-of 2.0))
 (test-eqv "clipped from below" -1.0 (sample-of -3.0))
 (test-eqv "infinity is clipped" 1.0 (sample-of +inf.0))
 (test-eqv "NaN is silenced" 0.0 (sample-of +nan.0))
 (test-eqv "void is silenced" 0.0 (sample-of (void)))
 (test-eqv "#f is silenced" 0.0 (sample-of #f))
 (sound:set-dsp! (λ (time channel) (car '())))
 (test-eqv "error is silenced" 0.0 (sound:write-callback 1.0 0))
 (test-eqv "now follows audio time" 1.0 (sound:now)))

(sound:hush!)
(finish-tests)
