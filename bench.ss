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


(collect-maximum-generation 6)
(collect-generation-radix 2)
(optimize-level 2)


(import (chezscheme)
        (srfi s42 eager-comprehensions)
        (ad-libitum common)
        (ad-libitum signal)
        (prefix (ad-libitum control) ctrl:)
        (prefix (ad-libitum oscillator) osc:)
        (prefix (ad-libitum envelope) env:)
        (prefix (ad-libitum filter) filter:)
        (prefix (ad-libitum instrument) inst:)
        (prefix (ad-libitum noise) noise:)
        (prefix (ad-libitum sound) sound:))

(define seconds
  (let ([args (command-line-arguments)])
    (if (null? args) 10 (string->number (car args)))))

(define only (getenv "ONLY"))

;; GC pauses

(define (seconds-of t) (+ (time-second t) (/ (time-nanosecond t) 1e9)))

(define gc-count 0)
(define max-gc-pause 0.0)

(collect-request-handler
 (λ ()
   (let ([start (current-time 'time-monotonic)])
     (collect)
     (let ([pause (seconds-of
                   (time-difference (current-time 'time-monotonic) start))])
       (set! gc-count (+ gc-count 1))
       (set! max-gc-pause (max max-gc-pause pause))))))

;; render like chez-soundio does, into a buffer of 1024 frames

(define buffer (make-bytevector (* 4 *channels* 1024)))

(define (render frames)
  (let ([sample-period (inexact (/ *sample-rate*))])
    (let loop ([start 0])
      (when (< start frames)
        (let ([n (min 1024 (- frames start))])
          (do ([frame 0 (+ frame 1)]) ((= frame n))
            (let ([time (fl* (fixnum->flonum (+ start frame)) sample-period)])
              (do ([channel 0 (+ channel 1)]) ((= channel *channels*))
                (bytevector-ieee-single-native-set!
                 buffer
                 (* 4 (+ (* frame *channels*) channel))
                 (sound:write-callback time channel)))))
          (loop (+ start n)))))))

(define (bench name make-signal)
  (when (or (not only) (string=? only name))
    (sound:set-dsp! (make-signal))
    (collect (collect-maximum-generation))
    (set! gc-count 0)
    (set! max-gc-pause 0.0)
    (let ([frames (* seconds *sample-rate*)]
          [before (statistics)])
      (render frames)
      (let* ([stats (sstats-difference (statistics) before)]
             [cpu (seconds-of (sstats-cpu stats))]
             [gc (seconds-of (sstats-gc-cpu stats))])
        (printf "~24a ~6,1fx RT ~7,0f ns/frame ~7,0f B/frame  GC ~4,1f% ~5d GCs, max pause ~5,2f ms\n"
                name
                (/ seconds cpu)
                (/ (* cpu 1e9) frames)
                (/ (sstats-bytes stats) frames)
                (* 100 (/ gc cpu))
                gc-count
                (* 1000 max-gc-pause))))))

;; compositions

(define (mix* signals) (apply mix signals))

(define (adsr start duration)
  (env:adsr (~< start) (~< (+ start duration))
            (~< 0.01) (~< 0.1) (~< 0.7) (~< 0.3)))

(bench "sine" (λ () (*~ (~< 0.2) (osc:sine/// 440.0))))

(bench "vibrato"
       (λ () (osc:sine/// (+~ (~< 440.0) (*~ (~< 5.0) (osc:sine/// 6.0))))))

(bench "additive, 16 partials"
       (λ ()
         (let ([f (~< 110.0)])
           (mix* (list-ec (: k 1 17)
                          (*~ (~< (/ 1.0 k))
                              (osc:sine/// (*~ (~< (inexact k)) f) (~< 0.0))))))))

(define (subtractive-voice frequency start cutoff)
  (*~ (adsr start 2.0)
      (filter:biquad-lpf (~< 2.0)
                         cutoff
                         (+~ (osc:saw/// frequency)
                             (osc:pulse/// (~< 0.3) (* 1.01 frequency))))))

(bench "subtractive, 8 voices"
       (λ ()
         (mix* (list-ec (: i 8)
                        (subtractive-voice (* 110.0 (+ 1 i)) (* 0.25 i)
                                           (~< 1200.0))))))

(bench "filter sweep, 8 voices"
       (λ ()
         (mix* (list-ec (: i 8)
                        (subtractive-voice
                         (* 110.0 (+ 1 i)) (* 0.25 i)
                         (+~ (~< 1200.0) (*~ (~< 800.0) (osc:sine/// 0.5))))))))

(bench "drums and echo"
       (λ ()
         (let* ([beat 0.5]
                [kick-start (~< (* beat (floor (/ time beat))))]
                [kick-envelope (env:impulse kick-start (+~ kick-start (~< 0.01)))]
                [kick (*~ kick-envelope
                          (osc:sine/// (+~ (~< 50.0) (*~ (~< 200.0) kick-envelope))))]
                [hat-start (~< (+ 0.25 (* beat (floor (/ time beat)))))]
                [hat (*~ (env:impulse hat-start (+~ hat-start (~< 0.002)))
                         (filter:biquad-hpf (~< 1.0) (~< 8000.0) noise:white))])
           (filter:echo (~< 0.375) (~< 0.4) (+~ kick (*~ (~< 0.3) hat))))))

(bench "wavetable, 8 voices"
       (λ ()
         (let ([table (osc:unroll (osc:tri/// 110.0) 110.0)])
           (mix* (list-ec (: k 1 9) (osc:sampler/// table (* 110.0 k)))))))

(bench "transitions"
       (λ ()
         (ctrl:define-control frequency 440.0)
         (ctrl:define-control amplitude 0.2)
         (*~ (env:linear-transition (~< 0.05) amplitude~)
             (osc:sine/// (env:quadratic-transition (~< 0.05) frequency~)))))

(bench "polyphony, 16 voices"
       (λ ()
         (let-values ([(signal play-note)
                       (inst:make-polyphony
                        16
                        (λ (frequency start)
                          (*~ (env:adsr (~< start) (~< (+ start 0.2))
                                        (~< 0.005) (~< 0.05) (~< 0.5) (~< 0.1))
                              (osc:tri/// (~< frequency) (~< 0.0)))))])
           (let ([next 0.0])
             (~<
              (when (and (zero? channel) (>= time next))
                (play-note (* 220.0 (+ 1 (random 4))) time)
                (set! next (+ next 0.1)))
              (<~ signal))))))

(sound:hush!)
