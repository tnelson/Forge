#lang racket/base

; Test failures must always give a non-zero exit status. This includes 
; if test_keep last is turned on. 

(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path here ".")

; Run a Forge file in a subprocess, checks exit value. 
(define (run-forge-file filename)
  (define output (open-output-string))
  (define ok? (parameterize ([current-output-port output] [current-error-port output])
                (system* (find-exe) (build-path here filename))))
  (values ok? (get-output-string output)))

(module+ test
  (let-values ([(ok? output) (run-forge-file "bsl_multiple_failures.frg")])
    (check-false ok?)
    (check-regexp-match #rx"Failed test t1.*Failed test t2.*2 tests failed" output))
  (let-values ([(ok? output) (run-forge-file "test-keep-last-termination-helper.frg")])
    (check-false ok?)
    (check-regexp-match #rx"Failed test collected_failure.*Upper bound too large" output)))
