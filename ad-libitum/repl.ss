(library (ad-libitum repl (1))
  (export start-repl-server)
  (import (chezscheme)
          (only (soundio) usleep)
          (prefix (bsd-sockets) sock:))
  ;; <open-socket>
  (define (open-socket)
    (let ([socket (sock:create-socket
                   sock:socket-domain/internet
                   sock:socket-type/stream
                   sock:socket-protocol/auto)])
      ;; <bind-socket>
      (sock:bind-socket socket (sock:string->internet-address "127.0.0.1:37146"))
      ;; </bind-socket>

      ;; <listen-socket>
      (sock:listen-socket socket 1024)
      ;; </listen-socket>

      socket
      ))
  ;; </open-socket>

  ;; <spawn-remote-repl>
  ;; <spawn-remote-repl-options>
  (define polling-microseconds 50000)
  (define max-chunk-length 65536)
  (define max-pending-length (* 16 max-chunk-length))
  (define code-tx (make-transcoder (utf-8-codec) (eol-style lf) (error-handling-mode replace)))
  ;; </spawn-remote-repl-options>

  ;; <repl-read-forms>
  (define (bytevector-concat a b)
    (let ([c (make-bytevector (+ (bytevector-length a) (bytevector-length b)))])
      (bytevector-copy! a 0 c 0 (bytevector-length a))
      (bytevector-copy! b 0 c (bytevector-length a) (bytevector-length b))
      c))
  
  ;; Chez Scheme reports truncated input as "unexpected end-of-file reading ..."
  (define (incomplete-input? condition)
    (let ([message (with-output-to-string
                     (lambda () (display-condition condition)))]
          [pattern "end-of-file"])
      (let loop ([i 0])
        (and (<= (+ i (string-length pattern)) (string-length message))
             (or (string=? pattern
                           (substring message i (+ i (string-length pattern))))
                 (loop (+ i 1)))))))
  
  (define (read-forms bytes)
    (guard (e [(incomplete-input? e) 'incomplete]
              [else e])
      (let ([p (open-bytevector-input-port bytes code-tx)])
        (let loop ([forms '()])
          (let ([x (read p)])
            (if (eof-object? x)
                (reverse forms)
                (loop (cons x forms))))))))
  
  (define http-methods
    '("GET " "POST " "PUT " "HEAD " "DELETE " "OPTIONS " "PATCH " "CONNECT " "TRACE "))
  
  (define (http-request? bytes)
    (let ([s (bytevector->string bytes code-tx)])
      (exists (lambda (method)
                (and (>= (string-length s) (string-length method))
                     (string=? method (substring s 0 (string-length method)))))
              http-methods)))
  ;; </repl-read-forms>

  (define (spawn-remote-repl socket address)
    (fork-thread
     (lambda ()
       (let* (
              ;; <repl-send-helpers>
              [call-with-send-port
               (lambda (f)
                 (let ([response (call-with-bytevector-output-port f code-tx)])
                   (sock:send-to-socket socket response address)))]
              [send-prompt
               (lambda ()
                 (call-with-send-port (lambda (p) (display "> " p))))]
              [close-connection
               (lambda ()
                 (printf "REPL @ ~s closed\r\n" (sock:internet-address->string address))
                 (guard (_ [else #f]) (sock:close-socket socket)))]
              ;; </repl-send-helpers>

              )
         (guard (e [else (printf "REPL error @ ~s: "
                                 (sock:internet-address->string address))
                         (display-condition e)
                         (newline)
                         (close-connection)])
           (send-prompt)
           ;; <repl-loop>
           (let loop ([pending (make-bytevector 0)]
                      [first-message? #t])
             (usleep 0 polling-microseconds)
             (let-values ([(chunk _) (sock:receive-from-socket socket max-chunk-length)])
               (cond
                [(not chunk) (loop pending first-message?)]
                [(zero? (bytevector-length chunk)) (close-connection)]
                [else
                 (let ([pending (bytevector-concat pending chunk)])
                   (if (and first-message? (http-request? pending))
                       (begin
                         (printf "REPL @ ~s: dropping HTTP request\r\n"
                                 (sock:internet-address->string address))
                         (close-connection))
                       (let ([forms (read-forms pending)])
                         (cond
                          [(list? forms)
                           ;; <repl-read-eval-print>
                           (for-each
                            (lambda (x)
                              (printf "> ~s\r\n" x)
                              (call-with-send-port
                               ;; <repl-eval-print>
                               (lambda (p)
                                 (let* (
                                        ;; <repl-eval>
                                        [result #f]
                                        [output
                                         (with-output-to-string
                                           (lambda ()
                                             (set! result (guard (x [else (display-condition x)]) (eval x)))))]
                                        ;; </repl-eval>

                                        )
                                   ;; <repl-print>
                                   (printf "| ~s\r\n" output)
                                   (printf "< ~s\r\n" result)
                                   (display output p)
                                   (display result p)
                                   (newline p)
                                   ;; </repl-print>

                                   )
                                 )
                               ;; </repl-eval-print>

                               ))
                            forms)
                           (send-prompt)
                           ;; </repl-read-eval-print>

                           (loop (make-bytevector 0) #f)]
                          [(and (eq? forms 'incomplete)
                                (< (bytevector-length pending) max-pending-length))
                           (loop pending #f)]
                          [else
                           (call-with-send-port
                            (lambda (p)
                              (if (condition? forms)
                                  (display-condition forms p)
                                  (display "input is too long" p))
                              (newline p)))
                           (send-prompt)
                           (loop (make-bytevector 0) #f)]))))])))
           ;; </repl-loop>

           )))))
  ;; </spawn-remote-repl>

  ;; <accept-connections>
  (define (accept-connections repl-server-socket)
    (fork-thread
     (lambda ()
       (let loop ()
         (usleep 0 polling-microseconds)
         (guard (e [else (printf "REPL accept error: ")
                         (display-condition e)
                         (newline)])
           (let-values ([(socket address) (sock:accept-socket repl-server-socket)])
             (when socket
               (printf "New REPL @ ~s\r\n" (sock:internet-address->string address))
               (spawn-remote-repl socket address))))
         (loop)))))
  ;; </accept-connections>

  ;; <start-repl-server>
  (define (start-repl-server)
    (accept-connections (open-socket)))
  ;; </start-repl-server>

  )
