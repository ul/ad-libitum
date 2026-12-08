#!chezscheme
(library (ad-libitum oscillator (1))
  (export phasor ///
          sine cosine square pulse tri saw sampler unroll
          sine/// cosine/// square/// pulse/// tri/// saw/// sampler///
          )
  (import (chezscheme)
          (srfi s42 eager-comprehensions)
          (ad-libitum common)
          (ad-libitum signal))

  ;; <phasor>
  (define (dynamic-phasor frequency phase0)
    (let ([previous-times (make-channel-vector 0.0)]
          [previous-phases (make-channel-vector 0.0)]
          [sample-period (inexact (/ *sample-rate*))])
      (~<
       (let* ([previous-time (channel-ref previous-times)]
              [phase-delta (if (< previous-time time)
                               (fl* (->fl (<~ frequency)) sample-period)
                               0.0)]
              [next-phase (flfrac (fl+ (channel-ref previous-phases) phase-delta))])
         (channel-set! previous-times time)
         (channel-set! previous-phases next-phase)
         (flfrac (fl+ (->fl (<~ phase0)) next-phase))))))
  
  (define~ (static-phasor frequency phase0)
    (flfrac (fl+ (fl* (->fl time) frequency) phase0)))
  
  (define (->signal x)
    (if (number? x)
        (constant (inexact x))
        x))
  
  (define phasor
    (case-lambda
      [(frequency phase0)
       (if (and (number? frequency) (number? phase0))
           (static-phasor (inexact frequency) (inexact phase0))
           (dynamic-phasor (->signal frequency) (->signal phase0)))]
      [(frequency)
       (phasor frequency 0.0)]))
  
  (alias /// phasor)
  ;; </phasor>

  ;; <waveforms>
  (define~ (sine phase)
    (flsin (fl* 2π (->fl (<~ phase)))))
  
  (define~ (cosine phase)
    (flcos (fl* 2π (->fl (<~ phase)))))
  
  (define~ (square phase)
    (if (< (<~ phase) 0.5)
        1.0
        -1.0))
  
  ;; when `pulse-width' is `(constant 0.5)' it's identical to `square-wave'
  (define~ (pulse pulse-width phase)
    (if (< (<~ phase) (<~ pulse-width))
        1.0
        -1.0))
  
  (define~ (tri phase)
    (let ([phase (->fl (<~ phase))])
      (if (fl< phase 0.5)
          (fl- (fl* 4.0 phase) 1.0)
          (fl+ (fl* -4.0 phase) 3.0))))
  
  (define~ (saw phase)
    (fl- (fl* 2.0 (->fl (<~ phase))) 1.0))
  
  (define (sampler table phase)
    (let* ([N (vector-length (vector-ref table 0))]
           [N-1 (- N 1)]
           [n (fixnum->flonum N)])
      (~< (let ([position (fl* n (->fl (<~ phase)))])
            (let ([i (-> position
                         (fltruncate)
                         (flonum->fixnum)
                         (clamp 0 N-1))]
                  [a (flfrac position)]
                  [table (channel-ref table)])
              (+ (* (fl- 1.0 a) (vector-ref table i))
                 (* a (vector-ref table (fxmodulo (fx+ i 1) N)))))))))
  
  (define (unroll signal base-frequency)
    (let* ([n (-> *sample-rate* (/ base-frequency) (round) (exact))]
           [table (make-channel-vector)])
      (do-ec (: channel *channels*)
             (channel-set! table (make-vector n)))
      ;; channel is in inner loop because many `signal' functions
      ;; rely on ordered sample-by-sample execution
      (do-ec (: sample n)
             (: channel *channels*)
             (vector-set!
              (channel-ref table)
              sample
              (signal (/ sample *sample-rate*) channel)))
      table))
  
  (define sine/// (∘ sine phasor))
  (define cosine/// (∘ cosine phasor))
  (define square/// (∘ square phasor))
  (define pulse///
    (case-lambda
      [(pulse-width frequency phase0)
       (pulse pulse-width (phasor frequency phase0))]
      [(pulse-width frequency)
       (pulse pulse-width (phasor frequency))]))
  (define tri/// (∘ tri phasor))
  (define saw/// (∘ saw phasor))
  (define sampler///
    (case-lambda
      [(table frequency) (sampler table (phasor frequency))]
      [(table frequency phase0) (sampler table (phasor frequency phase0))]))
  ;; </waveforms>

  )
