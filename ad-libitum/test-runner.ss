;; <add-library-directories>
(define (add-library-directory dir)
  (library-directories
   (cons dir (library-directories))))

(define (add-library-directories . dirs)
  (unless (null? dirs)
    (add-library-directory (car dirs))
    (apply add-library-directories (cdr dirs))))

(add-library-directories
 "./chez-soundio"
 "./chez-portmidi"
 "./chez-sockets")
;; </add-library-directories>


(import
 (chezscheme)
 (srfi s42 eager-comprehensions)
 (srfi s64 testing)
 (ad-libitum common)
 (ad-libitum signal)
 )

(define (ad-libitum-on-test-end runner)
  (let ((kind (test-result-ref runner 'result-kind)))
    (when (memq kind '(fail xpass))
      (let* ((results (test-result-alist runner))
             (test-name (assq 'test-name results))
             (expected-value (assq 'expected-value results))
             (actual-value (assq 'actual-value results)))
        (display (if (eq? kind 'xpass) "XPASS" "FAIL"))
        (when test-name
          (display " ")
          (display (cdr test-name)))
        (newline)
        (when expected-value
          (printf "  Expected: ~s\n" (cdr expected-value)))
        (when actual-value
          (printf "  Actual:   ~s\n" (cdr actual-value)))))))

(define *runner*
  (let ((runner (test-runner-simple)))
    (test-runner-reset runner)
    (test-runner-on-test-end! runner ad-libitum-on-test-end)
    runner))

(test-runner-current *runner*)

(define (finish-tests)
  (exit (if (zero? (+ (test-runner-fail-count *runner*)
                      (test-runner-xpass-count *runner*)))
            0
            1)))

;; feed signal sample by sample to every channel in order, like audio
;; callback does, and collect channel 0
(define (render signal n)
  (let ([out (make-vector n 0.0)])
    (do-ec (: i n)
           (: channel *channels*)
           (let ([x (signal (/ (inexact i) *sample-rate*) channel)])
             (when (zero? channel)
               (vector-set! out i x))))
    out))

(define (vector-max-difference distance a b)
  (fold-ec 0.0 (: i (vector-length a))
           (distance (vector-ref a i) (vector-ref b i))
           max))

(define (difference a b) (abs (- a b)))

(define (sleep-ms ms)
  (sleep (make-time 'time-duration (* ms 1000000) 0)))
