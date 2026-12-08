(library (ad-libitum filter (1))
  (export delay
          echo echo*
          lpf
          hpf
          biquad-lpf
          biquad-hpf)
  (import (except (chezscheme) delay)
          (ad-libitum common)
          (ad-libitum signal))
  ;; <delay>
  (define~ (delay Δt f)
    (f (- time (<~ Δt)) channel))
  ;; </delay>

  ;; <echo>
  (define *max-line-duration-slow* 10)
  (define *max-line-duration-fast* 1)
  
  ;; delay is clamped to [1 sample, max-line-duration)
  (define (make-echo max-line-duration)
    (λ (delay feedback signal)
      (let* ([line-size (exact (ceiling (* max-line-duration *sample-rate*)))]
             [max-delay (inexact (- line-size 1))]
             [lines (make-channel-vector)]
             [cursor -1])
        (do ([channel 0 (+ channel 1)])
            ((= channel *channels*) 0)
          (channel-set! lines (make-flvector line-size 0.0)))
        (cached
         (~<
          (when (zero? channel)
            (set! cursor (fxmodulo (fx+ cursor 1) line-size)))
          (let ([line (channel-ref lines)]
                [x (<~ signal)]
                [delay (-> (<~ delay)
                           (* *sample-rate*)
                           (inexact)
                           (clamp 1.0 max-delay)
                           (flround)
                           (flonum->fixnum))]
                [feedback (<~ feedback)])
            (let* ([i (fxmodulo (fx- cursor delay) line-size)]
                   [y (flvector-ref line i)]
                   [z (inexact (+ x (* feedback y)))])
              (flvector-set! line cursor z)
              z)))))))
  
  (define echo (make-echo *max-line-duration-fast*))
  (define echo* (make-echo *max-line-duration-slow*))
  ;; </echo>

  ;; <lpf>
  (define (lpf-frequency->α frequency)
    (let ([k (fl* (->fl frequency) *sample-angular-period*)])
      (fl/ k (fl+ k 1.0))))
  
  (define (lpf frequency x)
    (let ([ys (make-channel-vector 0.0)])
      (cached
       (~<
        (let* ([y-1 (channel-ref ys)]
               [α (lpf-frequency->α (<~ frequency))])
          (let ([y (fl+ y-1 (fl* α (fl- (->fl (<~ x)) y-1)))])
            (channel-set! ys y)
            y))))))
  ;; </lpf>

  ;; <hpf>
  (define (hpf-frequency->α frequency)
    (let ([k (fl* (->fl frequency) *sample-angular-period*)])
      (fl/ (fl+ k 1.0))))
  
  (define (hpf frequency x)
    (let ([xs (make-channel-vector 0.0)]
          [ys (make-channel-vector 0.0)])
      (cached
       (~<
        (let ([x-1 (channel-ref xs)]
              [y-1 (channel-ref ys)]
              [x (->fl (<~ x))]
              [α (hpf-frequency->α (<~ frequency))])
          (let ([y (fl* α (fl+ y-1 (fl- x x-1)))])
            (channel-set! xs x)
            (channel-set! ys y)
            y))))))
  ;; </hpf>

  ;; <make-biquad-filter>
  (define (make-biquad-filter make-coefficients)
    (λ (Q frequency x)
      (let ([xs-1 (make-channel-vector 0.0)]
            [xs-2 (make-channel-vector 0.0)]
            [ys-1 (make-channel-vector 0.0)]
            [ys-2 (make-channel-vector 0.0)]
            ;; Q and frequency the coefficients were computed for
            [Qs (make-channel-vector #f)]
            [frequencies (make-channel-vector #f)]
            ;; b0 b1 b2 a1 a2, already divided by a0
            [coefficients (make-channel-vector)])
        (do ([channel 0 (+ channel 1)])
            ((= channel *channels*))
          (channel-set! coefficients (make-flvector 5 0.0)))
        (cached
         (~<
          (let ([x (->fl (<~ x))]
                [Q (<~ Q)]
                [frequency (<~ frequency)]
                [c (channel-ref coefficients)])
            (unless (and (eqv? Q (channel-ref Qs))
                         (eqv? frequency (channel-ref frequencies)))
              (let* ([ω (fl* (->fl frequency) *sample-angular-period*)]
                     [sin-ω (flsin ω)]
                     [cos-ω (flcos ω)]
                     [α (fl/ sin-ω (fl* 2.0 (->fl Q)))])
                (let-values ([(b0 b1 b2 a0 a1 a2) (make-coefficients sin-ω cos-ω α)])
                  (let ([a0⁻¹ (fl/ a0)])
                    (flvector-set! c 0 (fl* b0 a0⁻¹))
                    (flvector-set! c 1 (fl* b1 a0⁻¹))
                    (flvector-set! c 2 (fl* b2 a0⁻¹))
                    (flvector-set! c 3 (fl* a1 a0⁻¹))
                    (flvector-set! c 4 (fl* a2 a0⁻¹)))))
              (channel-set! Qs Q)
              (channel-set! frequencies frequency))
            (let* ([x-1 (channel-ref xs-1)]
                   [x-2 (channel-ref xs-2)]
                   [y-1 (channel-ref ys-1)]
                   [y-2 (channel-ref ys-2)]
                   [y (fl- (fl+ (fl* (flvector-ref c 0) x)
                                (fl* (flvector-ref c 1) x-1)
                                (fl* (flvector-ref c 2) x-2))
                           (fl* (flvector-ref c 3) y-1)
                           (fl* (flvector-ref c 4) y-2))])
              (channel-set! xs-1 x)
              (channel-set! xs-2 x-1)
              (channel-set! ys-1 y)
              (channel-set! ys-2 y-1)
              y)))))))
  ;; </make-biquad-filter>

  ;; <biquad-lpf>
  (define (make-lpf-coefficients sin-ω cos-ω α)
    (let ([b0 (* 0.5 (- 1.0 cos-ω))])
      (values
       b0             ;; b0
       (- 1.0 cos-ω)  ;; b1
       b0             ;; b2
       (+ 1.0 α)      ;; a0
       (* -2.0 cos-ω) ;; a1
       (- 1.0 α)      ;; a2
       )))
  
  (define biquad-lpf (make-biquad-filter make-lpf-coefficients))
  ;; </biquad-lpf>

  ;; <biquad-hpf>
  (define (make-hpf-coefficients sin-ω cos-ω α)
    (let ([b0 (* 0.5 (+ 1.0 cos-ω))])
      (values
       b0             ;; b0
       (- -1.0 cos-ω) ;; b1
       b0             ;; b2
       (+ 1.0 α)      ;; a0
       (* -2.0 cos-ω) ;; a1
       (- 1.0 α)      ;; a2
       )))
  
  (define biquad-hpf (make-biquad-filter make-hpf-coefficients))
  ;; </biquad-hpf>

  )
