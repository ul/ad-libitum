(load "ad-libitum/test-runner.ss")

(import (ad-libitum scale))

(define (semitones ratio) (* 12.0 (log ratio 2.0)))

(test-group
 "scale"

 (test-approximate "minor sixth" 8.0 (semitones minor-sixth-interval) 1e-9)
 (test-approximate "minor seventh" 10.0 (semitones minor-seventh-interval) 1e-9)
 (test-approximate "major seventh" 11.0 (semitones major-seventh-interval) 1e-9)
 (test-approximate "tritone" 6.0 (semitones tritone-interval) 1e-9)
 (test-approximate "scale starts on base" 440.0 (car (make-scale 440.0 major-scale)) 1e-9)
 (test-approximate "major third in major scale"
   (* 440.0 third-interval) (caddr (make-scale 440.0 major-scale)) 1e-9))

(finish-tests)
