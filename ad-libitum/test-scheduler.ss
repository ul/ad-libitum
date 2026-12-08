(load "ad-libitum/test-runner.ss")

(import (prefix (ad-libitum scheduler) scheduler:))

(define (make-test-scheduler)
  (scheduler:simple-scheduler (lambda () 0.0)))

(test-group
 "scheduler"

 (let ([s (make-test-scheduler)]
       [counter 0])
   (scheduler:start-scheduler s)
   (scheduler:stop-scheduler s)
   (sleep-ms 50)
   (scheduler:schedule s 0.0 (lambda () (set! counter (+ counter 1))))
   (sleep-ms 50)
   (test-equal "stop right after start is not lost" 0 counter))

 (let ([s (make-test-scheduler)]
       [counter 0])
   (scheduler:start-scheduler s)
   (scheduler:start-scheduler s)
   (sleep-ms 20)
   (scheduler:stop-scheduler s)
   (sleep-ms 50)
   (scheduler:schedule s 0.0 (lambda () (set! counter (+ counter 1))))
   (sleep-ms 50)
   (test-equal "restart doesn't leave old loop running" 0 counter))

 (let ([s (make-test-scheduler)]
       [ran '()])
   (scheduler:start-scheduler s)
   (scheduler:schedule s 0.0 (lambda () (error 'test "expected failure")))
   (scheduler:schedule s 0.0 (lambda () (set! ran (cons 'ok ran))))
   (sleep-ms 50)
   (scheduler:stop-scheduler s)
   (test-equal "failing event doesn't stop others" '(ok) ran))

 (let ([s (make-test-scheduler)]
       [scheduled? #f]
       [observed? 'not-run])
   (scheduler:start-scheduler s)
   (scheduler:schedule
    s 0.0
    (lambda ()
      (fork-thread
       (lambda ()
         (scheduler:schedule s 1e9 void)
         (set! scheduled? #t)))
      (sleep-ms 100)
      (set! observed? scheduled?)))
   (sleep-ms 200)
   (scheduler:stop-scheduler s)
   (test-equal "running callback doesn't block scheduling" #t observed?)))

(finish-tests)
