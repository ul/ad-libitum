#!chezscheme
(library (ad-libitum signal (1))
  (export signal ~< <~ define-signal define~
          make-channel-vector channel-ref channel-set!
          constant silence ∅ unit
          mono cached
          live-signal live-value
          signal-sum signal-prod signal-diff signal-div
          +~ *~ -~ /~ ∑ ∏ mix pan phase->interval amplitude->phase)
  (import (chezscheme)
          (srfi s26 cut)
          (ad-libitum common))
  ;; <signal>
  (define-syntax (signal stx)
    (syntax-case stx ()
      [(k body ...)
       (with-syntax ([time (datum->syntax #'k 'time)]
                     [channel (datum->syntax #'k 'channel)])
         #'(λ (time channel) body ...))]))
  
  (alias ~< signal)
  
  (define-syntax (define-signal stx)
    (syntax-case stx ()
      [(k args body ...)
       (with-syntax ([time (datum->syntax #'k 'time)]
                     [channel (datum->syntax #'k 'channel)])
         #'(define args
             (λ (time channel)
               body ...)))]))
  
  (alias define~ define-signal)
  ;; </signal>

  ;; <channel>
  (define-syntax (make-channel-vector stx)
    (syntax-case stx ()
      [(k)
       (with-syntax ([*channels* (datum->syntax #'k '*channels*)])
         #'(make-vector *channels*))]
      [(k value)
       (with-syntax ([*channels* (datum->syntax #'k '*channels*)])
         #'(make-vector *channels* value))]))
  
  (define-syntax (channel-ref stx)
    (syntax-case stx ()
      [(k name)
       (with-syntax ([channel (datum->syntax #'k 'channel)])
         #'(vector-ref name channel))]))
  
  (define-syntax (channel-set! stx)
    (syntax-case stx ()
      [(k name value)
       (with-syntax ([channel (datum->syntax #'k 'channel)])
         #'(vector-set! name channel value))]))
  ;; </channel>

  ;; <constant>
  (define~ (constant amplitude) amplitude)
  ;; </constant>

  ;; <silence>
  (define~ silence 0.0)
  (alias ∅ silence)
  ;; </silence>

  (define~ unit 1.0)

  (define-syntax (<~ stx)
    (syntax-case stx ()
      [(k signal)
       (with-syntax ([time (datum->syntax #'k 'time)]
                     [channel (datum->syntax #'k 'channel)])
         #'(signal time channel))]))

  ;; <mono>
  (define (mono signal)
    (let ([x 0.0])
      (~<
       (when (zero? channel)
         (set! x (<~ signal)))
       x)))
  ;; </mono>

  ;; <cached>
  (define (cached signal)
    (let ([times (make-flvector *channels* +nan.0)]
          [samples (make-channel-vector 0.0)])
      (~<
       (let ([t (->fl time)])
         (if (fl= t (flvector-ref times channel))
             (channel-ref samples)
             (let ([sample (<~ signal)])
               (flvector-set! times channel t)
               (channel-set! samples sample)
               sample))))))
  ;; </cached>

  ;; <live-signal>
  (define~ (live-signal symbol) (<~ (top-level-value symbol)))
  ;; </live-signal>

  ;; <live-value>
  (define~ (live-value symbol) (top-level-value symbol))
  ;; </live-value>

  ;; <signal-operators>
  (define~ (signal-sum* x y)
    (+ (<~ x) (<~ y)))
  
  (define (signal-sum x . xs)
    (fold-left signal-sum* x xs))
  
  (define~ (signal-prod* x y)
    (* (<~ x) (<~ y)))
  
  (define (signal-prod x . xs)
    (fold-left signal-prod* x xs))
  
  (define (signal-diff x . xs)
    (let ([y (apply signal-sum xs)])
      (~< (- (<~ x) (<~ y)))))
  
  (define (signal-div x . xs)
    (let ([y (apply signal-prod xs)])
      (~< (/ (<~ x) (<~ y)))))
  
  (alias +~ signal-sum)
  (alias *~ signal-prod)
  (alias -~ signal-diff)
  (alias /~ signal-div)
  
  (define ∑ (cut apply signal-sum <...>))
  
  (define ∏ (cut apply signal-prod <...>))
  
  ;; normalizing +~
  (define (mix . args)
    (*~ (∑ args) (constant (inexact (/ (sqrt (length args)))))))
  
  (define~ (pan p)
    (let ([p (* 0.5 (+ 1.0 (<~ p)))])
      (if (zero? channel)
          (- 1.0 p)
          p)))
  
  (define~ (phase->interval phase start end)
    (let ([phase (<~ phase)]
          [start (<~ start)]
          [end (<~ end)])
      (+ start (* phase (- end start)))))
  
  (define~ (amplitude->phase s)
    (* 0.5 (+ 1.0 (<~ s))))
  ;; </signal-operators>

  )
