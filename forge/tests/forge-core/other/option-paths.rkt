#lang forge/core

; Tests for Forge options that contain file paths (e.g., that resolution is done properly).

(require (only-in rackunit check-equal?)
         racket/runtime-path)

(define-runtime-path here ".")
(define absolute (path->string (build-path here "some-solver.sh")))

(define (option-after-setting option value)
  (set-option! option value #:original-path here)
  (forge:get-option forge:curr-state option))

(check-equal? (option-after-setting 'solver "some-solver.sh") absolute)
(check-equal? (option-after-setting 'solver absolute) absolute)
(check-equal? (option-after-setting 'sterling_viz "some-solver.sh") absolute)
(check-equal? (option-after-setting 'sterling_viz absolute) absolute)
(check-equal? (option-after-setting 'sterling_viz (list "some-solver.sh" absolute)) (list absolute absolute))
