#lang racket/base

; This is specific to the kodkod/pardinus back end for the moment.
; (For SMT etc., see and update eval-model.rkt.)

(require forge/sigs-structs
         forge/lang/ast
         forge/solver-specific/translate-to-kodkod-cli
         forge/solver-specific/translate-from-kodkod-cli)
(require (prefix-in pardinus: forge/pardinus-cli/server/kks))

; Enable dynamic check before sending query to Pardinus
(require forge/last-checker
         forge/choose-lang-specific)

(provide evaluate)

; TODO: instance isn't used
;  always evaluates with respect to solver's current state
(define (evaluate run instance expression #:state [state 0])
  (unless (is-sat? run)
    (raise-user-error (format "Can't evaluate on unsat run. Expression: ~a" expression)))
  (define-values (expr-name interpretter)
    (cond [(node/expr? expression)
           (checkExpression run expression '() (get-checker-hash))
           (define currents (Run-kodkod-currents run))
           (define expression-number (Kodkod-current-expression currents)) 
           (set-Kodkod-current-expression! currents (add1 expression-number))
           (values (pardinus:e expression-number)
                   interpret-expr)]
          [(node/formula? expression)
           (checkFormula run expression '() (get-checker-hash))
           (define currents (Run-kodkod-currents run))
           (define formula-number (Kodkod-current-formula currents)) 
           (set-Kodkod-current-formula! currents (add1 formula-number))
           (values (pardinus:f formula-number)
                   interpret-formula)]
          [(node/int? expression)
           (checkInt run expression '() (get-checker-hash))
           (define currents (Run-kodkod-currents run))
           (define int-number (Kodkod-current-int currents)) 
           (set-Kodkod-current-int! currents (add1 int-number))
           (values (pardinus:i int-number)
                   interpret-int)]
          [else
           (error (format "Forge: unexpected input type to evaluate: ~a" expression))]))

  ;; The CLI evaluates at state zero. Shift the checked query as a whole,
  ;; so temporal operators inside it retain their usual trace semantics.
  ;; Integers round-trip through a singleton relation for the shift.
  (define (shift op expr)
    (for/fold ([v expr]) ([_ (in-range state)]) (op v)))
  (define query
    (cond [(zero? state) expression]
          [(node/formula? expression) (shift next_state/func expression)]
          [(node/expr? expression) (shift prime/func expression)]
          [else (sum/func (shift prime/func (sing/func expression)))]))

  (define all-rels (get-all-rels run))
  (define atom-names (Run-atoms run))

  (pardinus:cmd 
    [(get-stdin run)]
    ; which run are we asking about
    (pardinus:print-cmd "(with ~a" (Run-name run))
    ; which expression? define it.
    (pardinus:print-cmd-cont "(~a " expr-name)
    (interpretter run query all-rels atom-names '())
    (pardinus:print-cmd ")")
    ; call the engine's evaluator on that expression
    (pardinus:print-cmd "(evaluate ~a)" expr-name)
    (pardinus:print-cmd ")")
    ; end with EOI
    (pardinus:print-eoi))

  (define run-atoms (Run-atoms run))
  (translate-evaluation-from-kodkod-cli 
    (pardinus:read-evaluation (get-stdout run) (get-stderr run)) 
    run-atoms))
