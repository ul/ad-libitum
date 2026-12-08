(library (ad-libitum sound (1))
  (export start stop set-dsp! hush! *sample-rate* *channels* now)
  (import (chezscheme) (prefix (soundio) soundio:))
  ;; <sound>
  (define *time* 0.0)
  (define (now) *time*)
  
  (define (silence time channel) 0.0)
  (define *dsp* silence)
  (define (set-dsp! f) (set! *dsp* f))
  (define (hush!) (set-dsp! silence))
  
  ;; <report-error>
  (define (report-error where condition)
    (guard (_ [else #f])
      (printf "Ad Libitum ~a error: " where)
      (display-condition condition)
      (newline)
      (flush-output-port)))
  ;; </report-error>

  
  (define *last-dsp-error-time* -inf.0)
  
  (define (write-callback time channel)
    (set! *time* time)
    (guard (e [else
               (when (> time (+ *last-dsp-error-time* 1.0))
                 (set! *last-dsp-error-time* time)
                 (report-error "DSP" e))
               0.0])
      (*dsp* time channel)))
  
  (define *no-audio?* (and (getenv "AD_LIBITUM_NO_AUDIO") #t))
  
  (define *sound-out*
    (and (not *no-audio?*)
         (soundio:open-default-out-stream write-callback)))
  (define *sample-rate*
    (if *sound-out* (soundio:sample-rate *sound-out*) 44100))
  (define *channels*
    (if *sound-out* (soundio:channel-count *sound-out*) 2))
  
  (define (start) (when *sound-out* (soundio:start-out-stream *sound-out*)))
  (define (stop) (when *sound-out* (soundio:stop-out-stream *sound-out*)))
  ;; </sound>

  )
