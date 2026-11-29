#lang racket/base

; In the past, Forge has seen a number of different issues related to the Pardinus
; process' stderr logging. Here, we confirm that if the solver logs more than the OS
; pipe (whichever OS) can hold, Forge doesn't block. These tests also check that 
; long lines in reported stderr text are truncated before printing and that bad 
; replies are reported early, without waiting for the solver to terminate.  

(require rackunit
         racket/class
         racket/port
         racket/string
         compiler/find-exe
         forge/solver-specific/server-common
         (only-in forge/shared port-echo)
         (only-in forge/pardinus-cli/server/kks read-ack))

(define LOG-SIZE 1000000)
(define TIMEOUT-SECONDS 60)

; Mock solver: emits LOG-SIZE characters to stderr, then sends an ack on stdout and terminates.
(define child-code
  (format "(begin (display (make-string ~a #\\x) (current-error-port)) (flush-output (current-error-port)) (write '(ack 1)) (flush-output))"
          LOG-SIZE))

; Run a thunk in a thread, then returns its result (or 'timed-out)
(define (with-timeout thunk)
  (define result (box 'timed-out))
  (define worker (thread (lambda () (set-box! result (thunk)))))
  (sync/timeout TIMEOUT-SECONDS worker)
  (kill-thread worker)
  (unbox result))

(test-case "a solver that logs heavily to stderr does not block"
  (define server (new server%
                      [name "Stand-in"]
                      [initializer (lambda () (subprocess #f #f #f (find-exe) "-e" child-code))]))
  (send server initialize)
  (check-equal? (with-timeout (lambda () (read (send server stdout)))) '(ack 1))
  (check-equal? (with-timeout (lambda () (string-length (port->string (send server stderr))))) LOG-SIZE)
  (send server shutdown))

(test-case "port-echo cuts long lines"
  (define echoed (open-output-string))
  (port-echo (open-input-string (string-append "short\n" (make-string 5000 #\y) "\n")) echoed)
  (define lines (string-split (get-output-string echoed) "\n"))
  (check-equal? (car lines) "short")
  (check-true (< (string-length (cadr lines)) 1100))
  (check-true (string-contains? (cadr lines) "(4000 more characters)")))

(test-case "read-ack reports a bad reply while the solver's log is still open"
  (define-values (log-in log-out) (make-pipe #f))
  (write-string "partial log\n" log-out)
  (define echoed (open-output-string))
  (define outcome
    (with-timeout
     (lambda ()
       (parameterize ([current-error-port echoed])
         (with-handlers ([exn:fail? exn-message])
           (read-ack (open-input-string "(unexpected reply)") log-in))))))
  (check-true (and (string? outcome) (string-contains? outcome "Bad syntax in response from solver")))
  (check-true (string-contains? (get-output-string echoed) "partial log")))
