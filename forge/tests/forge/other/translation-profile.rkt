#lang racket/base

; Tests for option translation_profile, which reports translation costs at various granularities. 
; The tests work by running models in a subprocess. 

(require rackunit
         racket/file
         racket/list
         racket/string
         racket/system
         compiler/find-exe
         (only-in forge/solver-specific/pardinus-profile fmt-count))

; Helper to run model text in a fresh temp directory. Returns output. 
(define (run-model model . args)
  (define dir (make-temporary-file "forge-translation-profile-~a" 'directory))
  (define file (build-path dir "model.frg"))
  (call-with-output-file file (lambda (o) (write-string model o)))
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"FORGE_SOLVE_CACHE" #"off")
  (define out (open-output-string))
  (define ok?
    (parameterize ([current-environment-variables env]
                   [current-output-port out]
                   [current-error-port out]
                   [current-input-port (open-input-string "")])
      (apply system* (find-exe) (path->string file) "-O" "run_sterling" "'off" args)))
  (delete-directory/files dir)
  (values ok? (get-output-string out)))

; The table from a run 
(define (table output run)
  (define lines (string-split output "\n"))
  (define header (index-where lines (lambda (l) (string-prefix? l (format "Translation profile for ~a:" run)))))
  (define start (and header (for/last ([l (take lines header)] [i (in-naturals)]
                                       #:when (string-contains? l "#clauses:"))
                              i)))
  (and start
       (let ([rest (drop lines start)])
         (take rest (add1 (or (index-where rest (lambda (l) (string-contains? l "sum of own"))) 0))))))

(define (stats-clauses tbl)
  (fmt-count (string->number (second (regexp-match #rx"#clauses: ([0-9]+)" (first tbl))))))
(define (row tbl label)
  (for/first ([l tbl] #:when (string-prefix? (string-trim l) label)) (string-split (string-trim l))))
(define (sum-of-own tbl)
  (list-ref (row tbl "sum of own") 3))
(define (check-row tbl label)
  (check-not-false (row tbl label) (string-join tbl "\n")))
(define (check-sums tbl)
  (check-equal? (sum-of-own tbl) (stats-clauses tbl) (string-join tbl "\n")))

(define model #<<EOF
#lang forge
sig Node { next: lone Node }
sig A { r: set A }
pred acyclic { all n: Node | n not in n.^next }
pred cyc { some n: Node | n in n.^next }
pred both { acyclic cyc }
pred wheat secret { some a: A | #(a.r) > 2 }
pred open1 { some a: A | a in a.r }
option translation_profile on
test expect {
  t1: { both } for 4 Node, 4 A is unsat
  t2: { acyclic } for 4 Node, 4 A is sat
}
option translation_profile calls
test expect { c1: { both } for 4 Node, 4 A is unsat }
option translation_profile lines
test expect { s: { secret open1 } for 4 Node, 4 A is sat }
EOF
  )

; unsat and temporal (will be translated up to length 4) 
(define temporal-model #<<EOF
#lang forge
option problem_type temporal
option max_tracelength 4
sig Light { var on: lone Light }
pred toggle { all l: Light | l.on' != l.on }
test expect { t: { some Light and always toggle and always no on } for 2 Light is unsat }
EOF
  )

(module+ test
  (let-values ([(ok? out) (run-model model)])
    (check-true ok? out)

    ; For each predicate, one table per test, clause counts add up.
    (for ([run '("t1" "t2")])
      (define tbl (table out run))
      (check-not-false tbl (format "no table for ~a in:~n~a" run out))
      (when tbl
        (check-sums tbl)
        (check-row tbl "acyclic")
        (check-row tbl "field Node.next")
        (check-row tbl "(symmetry breaking)")
        (when (equal? run "t1")
          (check-row tbl "both")
          (check-row tbl "cyc"))))

    ; Calls mode 
    (let ([tbl (table out "c1")])
      (check-not-false tbl out)
      (when tbl
        (check-sums tbl)))

    ; Check lines mode: source lines, but exclude sealed "wheat" (instead debit caller)
    (let ([tbl (table out "s")])
      (check-not-false tbl out)
      (when tbl
        (check-row tbl "open1")
        (check-not-false (findf (lambda (l) (string-contains? l "model.frg:8")) tbl) (string-join tbl "\n"))
        (check-false (row tbl "secret") (string-join tbl "\n"))
        (check-false (findf (lambda (l) (or (string-contains? l "model.frg:7") (string-contains? l "> 2"))) tbl)
                     (string-join tbl "\n"))
        (check-sums tbl))))

  ; Check temporal problems (summing of trace lengths)
  (let-values ([(ok? out) (run-model temporal-model "-O" "translation_profile" "'on")])
    (check-true ok? out)
    (define tbl (table out "t"))
    (check-not-false tbl out)
    (when tbl
      (check-row tbl "toggle")
      (check-row tbl "(trace encoding)")
      (check-not-false (findf (lambda (l) (string-contains? l "summed over the 4 translations")) tbl)
                       (string-join tbl "\n")))))
