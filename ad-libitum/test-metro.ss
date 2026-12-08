(load "ad-libitum/test-runner.ss")

(import (ad-libitum metro))

(test-group
 "metro"

 (test-equal "beat playing at time" 0.0 (time->beat 0.6 60.0))
 (test-equal "next beat is not skipped" 1.0 (next-beat 0.6 60.0))
 (test-equal "early callback sees its own beat" 1.0 (time->beat 0.995 60.0))
 (test-equal "early callback schedules the following beat" 2.0 (next-beat 0.995 60.0))
 (test-equal "tempo" 3.0 (time->beat 1.5 120.0)))

(finish-tests)
